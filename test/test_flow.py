"""Flow control and signal order between Pyrlang and real Erlang nodes
(plan step PYRL-23).

- Signals sent while the connection is being set up keep their order.
- A Python process that does not read its inbox holds back the connection
  it gets messages from: the Erlang sender is suspended (``busy_dist_port``)
  and goes on once the process reads.
- ``await Node.send`` waits while the peer does not read (its node is
  stopped with SIGSTOP), instead of piling the data up in memory.

The load and fault versions of these are in ``test_overload.py``.
"""

import asyncio
import os
import signal
import sys
from typing import Any

import pytest
from conftest import TIMEOUT, ErlNode, started_node
from term import Atom

from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang


# A process with an inbox that it starts reading only when told to.
class Gate(Process):
    def __init__(self) -> None:
        self.open_ = asyncio.Event()
        self.got_: list[Any] = []
        super().__init__(passive=False)
        self.get_node().register_name(self, Atom("gate"))

    async def process_loop(self) -> None:
        await self.open_.wait()
        while not self.is_exiting_:
            self.got_.append(await self.inbox_.get())


async def _eval(erl: ErlNode, expr: str, timeout: float = TIMEOUT) -> str:
    return await asyncio.to_thread(erl.eval, expr, timeout)


@pytest.mark.asyncio
async def test_order_while_connecting(py_node: Node, erl_node: ErlNode) -> None:
    """Messages sent while the connection is set up, then one sent as soon
    as it is up, arrive in the order sent."""
    await _eval(erl_node, "register(sink, self()).")
    sender = Process(passive=True)
    dest = (Atom(erl_node.name), Atom("sink"))
    for i in range(50):
        py_node.send_nowait(sender.pid_, dest, i)
    assert await py_node.wait_dist_node(erl_node.name, TIMEOUT)
    await py_node.send(sender.pid_, dest, 50)
    got = await _eval(
        erl_node, "[receive X -> X after 5000 -> timeout end || _ <- lists:seq(0, 50)]."
    )
    assert got == "[%s]" % ",".join(str(i) for i in range(51))


@pytest.mark.asyncio
async def test_unread_inbox_suspends_erlang_sender(
    epmd_port: int, erl_node: ErlNode
) -> None:
    """Reading from the connection pauses while 100 messages wait in a
    process inbox: the Erlang sender is suspended by its busy distribution
    buffer, and finishes once the process reads; nothing is lost."""
    async with started_node(epmd_port, recv_backlog_messages=100) as node:
        gate = Gate()
        count = 30000
        await _eval(erl_node, "erlang:system_monitor(self(), [busy_dist_port]).")
        await _eval(
            erl_node,
            'Payload = binary:copy(<<"x">>, 1024), '
            "{Sender, Mon} = spawn_monitor(fun() -> "
            "[{gate, '%s'} ! {I, Payload} || I <- lists:seq(1, %d)], "
            "exit(done) end), ok." % (node.node_name_, count),
        )
        await asyncio.sleep(3)
        assert await _eval(erl_node, "is_process_alive(Sender).") == "true"
        busy = "receive {monitor, Sender, busy_dist_port, _} -> busy after 0 -> no end."
        assert await _eval(erl_node, busy) == "busy"
        gate.open_.set()
        done = (
            "receive {'DOWN', Mon, process, Sender, R} -> R after 30000 -> timeout end."
        )
        assert await _eval(erl_node, done, 40) == "done"
        await asyncio.wait_for(_until(lambda: len(gate.got_) == count), TIMEOUT)
        assert [m[0] for m in gate.got_] == list(range(1, count + 1))
        assert all(m[1] == b"x" * 1024 for m in gate.got_)


async def _until(check: Any) -> None:
    while not check():
        await asyncio.sleep(0.05)


@pytest.mark.asyncio
@pytest.mark.skipif(
    sys.platform == "win32", reason="suspending a process needs SIGSTOP"
)
async def test_send_waits_while_peer_does_not_read(
    py_node: Node, erl_node: ErlNode
) -> None:
    """With the Erlang node stopped, a loop of ``await send`` stops once
    the socket and ``dist_buf_busy_limit`` (1 MiB) are full, and goes on
    when the node continues; everything arrives in order."""
    await _eval(erl_node, "register(sink, self()).")
    os_pid = int((await _eval(erl_node, "os:getpid().")).strip('"'))
    sender = Process(passive=True)
    dest = (Atom(erl_node.name), Atom("sink"))
    await py_node.send(sender.pid_, dest, (-1, b""))  # connected
    payload = b"y" * 16384
    count = 4000  # 64 MiB
    sent = 0

    async def flood() -> None:
        nonlocal sent
        for i in range(count):
            await py_node.send(sender.pid_, dest, (i, payload))
            sent += 1
            await asyncio.sleep(0)

    os.kill(os_pid, signal.SIGSTOP)
    task = asyncio.get_running_loop().create_task(flood())
    try:
        await asyncio.sleep(3)
        stalled = sent
        # Socket buffers and the busy limit hold a few MiB, not 64.
        assert stalled < count // 2, stalled
        await asyncio.sleep(1)
        assert sent == stalled
    finally:
        os.kill(os_pid, signal.SIGCONT)
    await asyncio.wait_for(task, TIMEOUT)
    got = await _eval(
        erl_node,
        "receive {-1, _} -> ok end, lists:seq(0, %d) =:= "
        "[receive {I, B} when byte_size(B) =:= 16384 -> I after 10000 -> timeout end "
        "|| _ <- lists:seq(0, %d)]." % (count - 1, count - 1),
        60,
    )
    assert got == "true"
