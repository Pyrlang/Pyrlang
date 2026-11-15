"""SEND_SENDER and the trace-token forms of send and exit (plan step PYRL-11).

With real Erlang of every matrix release: plain and registered sends, the
same from a process with a ``seq_trace`` token (which makes OTP emit the
``_TT`` forms), and exits from a traced process. The Python receiver sees
who sent. A hand-driven peer covers what OTP no longer sends (``SEND_TT``
needs a peer without ``DFLAG_SEND_SENDER``) and shows what Pyrlang sends.
"""

import asyncio
import logging
from typing import Any, Optional

import pytest
from conftest import TIMEOUT, ErlNode, Mailbox, eventually
from raw_peer import PEER_FLAGS, FakeNode, RawPeer
from term import Atom, Pid

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# Erlang: run Expr with a seq_trace token set, then clear it.
TRACED = (
    "seq_trace:set_token(label, 17), seq_trace:set_token(send, true), "
    "%s, seq_trace:set_token([]), ok."
)


# A passive process that records each message with its sender.
class SenderBox(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.got_: asyncio.Queue[tuple[Optional[Pid], Any]] = asyncio.Queue()

    def handle_message_from(self, sender: Optional[Pid], msg: Any) -> None:
        self.got_.put_nowait((sender, msg))

    async def next(self) -> tuple[Optional[Pid], Any]:
        return await asyncio.wait_for(self.got_.get(), TIMEOUT)


def _control_numbers(caplog: pytest.LogCaptureFixture) -> set[int]:
    """Numbers of the control messages the node logged at DEBUG."""
    numbers = set()
    for record in caplog.records:
        if record.msg == "Dist msg_t=%s; ctrl_t=%s" and record.args:
            numbers.add(record.args[1][0])  # type: ignore[index]  # (msg, control)
    return numbers


async def _meet(node: Node, erl_node: ErlNode, box: SenderBox) -> Pid:
    """Connect; Erlang binds ``Py`` to the box's pid. The evaluating pid."""
    node.register_name(box, Atom("box"))
    await asyncio.to_thread(
        erl_node.eval, "{box, '%s'} ! {hello, self()}, ok." % node.node_name_
    )
    sender, (_, erl_pid) = await box.next()
    assert sender == erl_pid  # REG_SEND carries the sender
    await node.send(sender=box.pid_, receiver=erl_pid, message=box.pid_)
    bound = await asyncio.to_thread(
        erl_node.eval, "Py = receive P0 when is_pid(P0) -> P0 after 5000 -> no end, ok."
    )
    assert bound == "ok", erl_node.log()
    return erl_pid


@pytest.mark.asyncio
async def test_sends_from_erlang(
    erl_node: ErlNode, py_node: Node, caplog: pytest.LogCaptureFixture
) -> None:
    """A send to a pid arrives as SEND_SENDER (22) with the sender's pid."""
    caplog.set_level(logging.DEBUG, logger="pyrlang.dist_proto.base_dist_protocol")
    box = SenderBox()
    erl_pid = await _meet(py_node, erl_node, box)
    await asyncio.to_thread(erl_node.eval, "Py ! {direct, 1}, ok.")
    assert await box.next() == (erl_pid, (Atom("direct"), 1))
    assert {6, 22} <= _control_numbers(caplog)


@pytest.mark.asyncio
async def test_sends_from_traced_process(
    erl_node: ErlNode, py_node: Node, caplog: pytest.LogCaptureFixture
) -> None:
    """With a seq_trace token OTP sends SEND_SENDER_TT (23) and REG_SEND_TT
    (16); the messages and their senders arrive all the same."""
    caplog.set_level(logging.DEBUG, logger="pyrlang.dist_proto.base_dist_protocol")
    box = SenderBox()
    erl_pid = await _meet(py_node, erl_node, box)
    expr = TRACED % (
        "Py ! {traced, 1}, {box, '%s'} ! {traced_reg, 2}" % py_node.node_name_
    )
    assert await asyncio.to_thread(erl_node.eval, expr) == "ok", erl_node.log()
    got = [await box.next(), await box.next()]
    assert got == [
        (erl_pid, (Atom("traced"), 1)),
        (erl_pid, (Atom("traced_reg"), 2)),
    ]
    assert {16, 23} <= _control_numbers(caplog)


@pytest.mark.asyncio
async def test_exits_from_traced_process(
    erl_node: ErlNode, py_node: Node, caplog: pytest.LogCaptureFixture
) -> None:
    """exit/2 and a link exit from a traced process. OTP 25-29 send the link
    exit with the token (PAYLOAD_EXIT_TT, 25, since DFLAG_EXIT_PAYLOAD is
    negotiated; EXIT_TT, 13, without it) but exit/2 without one
    (PAYLOAD_EXIT2, 26). EXIT_TT and EXIT2_TT are covered by the hand-driven
    peer below."""
    caplog.set_level(logging.DEBUG, logger="pyrlang.dist_proto.base_dist_protocol")
    box = SenderBox()
    erl_pid = await _meet(py_node, erl_node, box)
    down = Mailbox()

    killed = Process(passive=True)
    py_node.monitor_process(origin_pid=down.pid_, target=killed.pid_)
    await py_node.send(sender=None, receiver=erl_pid, message=killed.pid_)
    await asyncio.to_thread(
        erl_node.eval,
        "Victim = receive P1 when is_pid(P1) -> P1 after 5000 -> no end, "
        + TRACED % "exit(Victim, traced_exit2)",
    )
    message = await asyncio.wait_for(down.messages_.get(), TIMEOUT)
    assert message[3:] == (killed.pid_, Atom("traced_exit2"))

    linked = Process(passive=True)
    py_node.monitor_process(origin_pid=down.pid_, target=linked.pid_)
    await py_node.send(sender=None, receiver=erl_pid, message=linked.pid_)
    await asyncio.to_thread(
        erl_node.eval,
        "Linked = receive P2 when is_pid(P2) -> P2 after 5000 -> no end, "
        "spawn(fun() -> link(Linked), seq_trace:set_token(label, 17), "
        "seq_trace:set_token(send, true), exit(traced_link_exit) end), ok.",
    )
    message = await asyncio.wait_for(down.messages_.get(), TIMEOUT)
    assert message[3:] == (linked.pid_, Atom("traced_link_exit"))
    assert {25, 26} <= _control_numbers(caplog)


#
# Hand-driven peer
#


async def _raw(node: Node, epmd_port: int, peer_flags: int) -> tuple[RawPeer, Pid]:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    name = FakeNode().name
    await peer.handshake_as_initiator(name, peer_flags=peer_flags)
    return peer, Pid(Atom(name), 7, 0, 1)


@pytest.mark.asyncio
@pytest.mark.parametrize("has_flag", [True, False], ids=["SEND_SENDER", "no_flag"])
async def test_what_pyrlang_sends(
    py_node: Node, epmd_port: int, has_flag: bool
) -> None:
    """To a pid: SEND_SENDER if the peer has the flag and the sender is
    known, else SEND. To a name: REG_SEND."""
    peer_flags = PEER_FLAGS | (flags.DFLAG_SEND_SENDER if has_flag else 0)
    peer, remote = await _raw(py_node, epmd_port, peer_flags)
    me = Process(passive=True).pid_
    try:
        await py_node.send(sender=me, receiver=remote, message=Atom("a"))
        await py_node.send(sender=None, receiver=remote, message=Atom("b"))
        await py_node.send(
            sender=me, receiver=(remote.node_name_, Atom("name")), message=Atom("c")
        )
        with_sender = (22, me, remote) if has_flag else (2, Atom(""), remote)
        assert await peer.recv_control() == (with_sender, Atom("a"))
        assert await peer.recv_control() == ((2, Atom(""), remote), Atom("b"))
        assert await peer.recv_control() == (
            (6, me, Atom(""), Atom("name")),
            Atom("c"),
        )
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_every_send_form_is_delivered(py_node: Node, epmd_port: int) -> None:
    """All six forms from a peer; the sender is known for all but SEND and
    SEND_TT, which have no sender field."""
    peer, remote = await _raw(py_node, epmd_port, PEER_FLAGS)
    box = SenderBox()
    py_node.register_name(box, Atom("box"))
    token = (1, 17, 0, remote, 0)
    try:
        peer.send_control((2, Atom(""), box.pid_), 1)
        peer.send_control((12, Atom(""), box.pid_, token), 2)
        peer.send_control((6, remote, Atom(""), Atom("box")), 3)
        peer.send_control((16, remote, Atom(""), Atom("box"), token), 4)
        peer.send_control((22, remote, box.pid_), 5)
        peer.send_control((23, remote, box.pid_, token), 6)
        got = [await box.next() for _ in range(6)]
        assert got == [
            (None, 1),
            (None, 2),
            (remote, 3),
            (remote, 4),
            (remote, 5),
            (remote, 6),
        ]
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_exit_tt_forms(py_node: Node, epmd_port: int) -> None:
    """EXIT_TT needs an active link like EXIT; EXIT2_TT does not."""
    peer, remote = await _raw(py_node, epmd_port, PEER_FLAGS)
    token = (1, 17, 0, remote, 0)
    unlinked, linked, killed = (Process(passive=True) for _ in range(3))
    try:
        peer.send_control((1, remote, linked.pid_))
        peer.send_control((13, remote, unlinked.pid_, token, Atom("ignored")))
        peer.send_control((13, remote, linked.pid_, token, Atom("link_exit")))
        peer.send_control((18, remote, killed.pid_, token, Atom("exit2")))
        await eventually(
            lambda: py_node.where_is_process(linked.pid_) is None
            and py_node.where_is_process(killed.pid_) is None,
            "exits not taken",
        )
        assert py_node.where_is_process(unlinked.pid_) is unlinked
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_reg_send_without_a_sender(erl_node: ErlNode, py_node: Node) -> None:
    """A message to a registered Erlang process sent with no sender arrives
    and leaves the connection up (OTP refuses ``undefined`` as the sender)."""
    name = py_node.node_name_
    await asyncio.to_thread(
        erl_node.eval,
        "Self = self(), pong = net_adm:ping('%s'), "
        "register(pyr_target, spawn(fun() -> "
        "receive M -> Self ! {got, M} end end))." % name,
    )
    await py_node.send(None, (Atom(erl_node.name), Atom("pyr_target")), Atom("hi"))
    expr = (
        "{receive {got, M} -> M after 5000 -> timeout end, "
        "lists:member('%s', nodes())}." % name
    )
    assert await asyncio.to_thread(erl_node.eval, expr) == "{hi,true}", erl_node.log()
    assert "Invalid distribution message" not in erl_node.log()
