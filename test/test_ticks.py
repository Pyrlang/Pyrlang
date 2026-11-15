"""Ticks follow the net tick time (plan step PYRL-10).

Both nodes use a net tick time of a few seconds; the clocks are real. With
Erlang: an idle connection survives three tick times, a stopped Erlang node
is given up after 1.0-1.25 tick times, and Erlang gives Pyrlang up when
Pyrlang stops ticking. With a hand-driven peer: the ticks themselves.
"""

import asyncio
import signal
import sys
import time
from collections.abc import AsyncIterator

import pytest
import pytest_asyncio
from conftest import TIMEOUT, ErlNode, ErlNodes, Mailbox, started_node
from raw_peer import FakeNode, RawPeer
from term import Atom, Pid

from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import BadArgError
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# Seconds: the net tick time of both sides in these tests.
TICKTIME = 4

# Scheduling slack allowed around the 1.0-1.25 tick times window.
SLACK = 0.6


@pytest_asyncio.fixture
async def node(epmd_port: int) -> AsyncIterator[Node]:
    """A Pyrlang node with a net tick time of ``TICKTIME`` seconds."""
    async with started_node(epmd_port, net_ticktime=TICKTIME) as n:
        yield n


@pytest.fixture
def erl(erl_nodes: ErlNodes) -> ErlNode:
    """An Erlang node with the same net tick time."""
    return erl_nodes.start(args=("-kernel", "net_ticktime", str(TICKTIME)))


async def _connect(node: Node, erl: ErlNode) -> None:
    ping = "net_adm:ping('%s')." % node.node_name_
    assert await asyncio.to_thread(erl.eval, ping) == "pong", erl.log()


def _connected(node: Node) -> str:
    return "lists:member('%s', nodes(connected))." % node.node_name_


async def _linked_process(node: Node, peer_pid: Pid) -> Mailbox:
    """A Python process linked to ``peer_pid``; the mailbox returned gets
    its DOWN message, which is how a test sees the connection go down."""
    proc = Process(passive=True)
    down = Mailbox()
    node.monitor_process(origin_pid=down.pid_, target=proc.pid_)
    await node.link(proc.pid_, peer_pid)
    return down


@pytest.mark.asyncio
async def test_idle_connection_stays_up(node: Node, erl: ErlNode) -> None:
    """Nothing but ticks for three tick times, and both still talk."""
    erl.eval(
        "register(echo, spawn(fun Loop() -> "
        "receive {From, M} -> From ! {echo, M}, Loop() end end))."
    )
    await _connect(node, erl)
    await asyncio.sleep(3 * TICKTIME)
    assert await asyncio.to_thread(erl.eval, _connected(node)) == "true", erl.log()
    mailbox = Mailbox()
    await node.send(
        sender=mailbox.pid_,
        receiver=(Atom(erl.name), Atom("echo")),
        message=(mailbox.pid_, 1),
    )
    assert await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT) == (Atom("echo"), 1)


@pytest.mark.asyncio
@pytest.mark.skipif(
    sys.platform == "win32", reason="suspending a process needs SIGSTOP"
)
async def test_stopped_erlang_node_is_given_up(node: Node, erl: ErlNode) -> None:
    await _connect(node, erl)
    inbox = Mailbox()
    node.register_name(inbox, Atom("meet"))
    erl.eval("{meet, '%s'} ! self(), ok." % node.node_name_)
    erl_pid = await asyncio.wait_for(inbox.messages_.get(), TIMEOUT)
    down = await _linked_process(node, erl_pid)
    await asyncio.sleep(1.5)  # let ticks flow both ways first

    erl.proc_.send_signal(signal.SIGSTOP)
    stopped = time.monotonic()
    try:
        message = await asyncio.wait_for(down.messages_.get(), 3 * TICKTIME)
        waited = time.monotonic() - stopped
    finally:
        erl.proc_.send_signal(signal.SIGCONT)
    assert message[4] == Atom("noconnection")
    # The node's last byte came up to a quarter tick time before the stop.
    assert 0.75 * TICKTIME - SLACK <= waited <= 1.25 * TICKTIME + SLACK, waited


@pytest.mark.asyncio
async def test_erlang_gives_up_a_stopped_pyrlang(node: Node, erl: ErlNode) -> None:
    """While the event loop is blocked Pyrlang sends no ticks, like a
    suspended process; Erlang's ``monitor_node`` fires."""
    await _connect(node, erl)
    await asyncio.sleep(1.5)
    erl.eval("monitor_node('%s', true)." % node.node_name_)
    time.sleep(1.5 * TICKTIME + 1)  # blocks the loop on purpose
    got = erl.eval("receive {nodedown, N} -> N after 0 -> none end.")
    assert got == "'%s'" % node.node_name_, erl.log()


#
# Hand-driven peer
#


async def _raw(node: Node, epmd_port: int) -> tuple[RawPeer, str]:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    name = FakeNode().name
    await peer.handshake_as_initiator(name)
    return peer, name


@pytest.mark.asyncio
async def test_silent_peer_is_ticked_then_dropped(node: Node, epmd_port: int) -> None:
    """An idle connection gets a tick every quarter tick time; a peer that
    never sends is dropped after 1.0-1.25 tick times."""
    peer, name = await _raw(node, epmd_port)
    down = await _linked_process(node, Pid(Atom(name), 7, 0, 1))
    assert (await peer.recv_control())[0][0] == 1  # the LINK
    start = time.monotonic()
    ticks = []
    try:
        while True:
            assert await peer.recv(4) == b""
            ticks.append(time.monotonic() - start)
    except (asyncio.IncompleteReadError, ConnectionError):
        closed = time.monotonic() - start
    finally:
        peer.close()
    assert TICKTIME - SLACK <= closed <= 1.25 * TICKTIME + SLACK, closed
    # LINK counted as activity for the first interval; then one per quarter.
    assert 3 <= len(ticks) <= 5, ticks
    gaps = [b - a for a, b in zip(ticks, ticks[1:])]
    assert all(abs(gap - TICKTIME / 4) < 0.4 for gap in gaps), gaps
    message = await asyncio.wait_for(down.messages_.get(), TIMEOUT)
    assert message[4] == Atom("noconnection")


@pytest.mark.asyncio
async def test_ticking_peer_stays_connected(node: Node, epmd_port: int) -> None:
    """A peer that only sends ticks is alive; and while the node itself
    sends data it sends no ticks."""
    peer, name = await _raw(node, epmd_port)
    box = Mailbox()
    node.register_name(box, Atom("box"))
    packets: list[bytes] = []

    async def read() -> None:
        while True:
            packets.append(await peer.recv(4))

    reading = asyncio.create_task(read())
    try:
        deadline = time.monotonic() + 3 * TICKTIME
        sent = 0
        while time.monotonic() < deadline:
            peer.send(b"", 4)
            # Data every 0.4 s, less than the tick interval of 1 s.
            await node.send(sender=None, receiver=(Atom(name), Atom("x")), message=sent)
            sent += 1
            await asyncio.sleep(0.4)
        peer.send_message(name, "box", Atom("still_here"))
        assert await asyncio.wait_for(box.messages_.get(), TIMEOUT) == Atom(
            "still_here"
        )
        assert not reading.done(), "the node closed the connection"
        assert len(packets) == sent
        assert b"" not in packets, "a tick although data was being sent"
    finally:
        reading.cancel()
        peer.close()


@pytest.mark.asyncio
@pytest.mark.parametrize("value", [0, -1])
async def test_net_ticktime_must_be_positive(value: int) -> None:
    with pytest.raises(BadArgError):
        Node(node_name="never@127.0.0.1", cookie="x", net_ticktime=value)
