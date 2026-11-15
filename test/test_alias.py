"""Process aliases (plan step PYRL-13): a reference as a send destination.

With real Erlang of every matrix release: a request/reply through an alias
in both directions, a message to a removed alias, and the alias of a process
that exited. A hand-driven peer shows what Pyrlang sends to peers with and
without ``DFLAG_ALIAS`` and sends what OTP does not (a token form on demand,
an alias that belongs to nobody).
"""

import asyncio
import logging
from typing import Any

import pytest
from conftest import TIMEOUT, Mailbox, Otp, Pair, eventually
from raw_peer import PEER_FLAGS, FakeNode, RawPeer
from term import Atom, Pid, Reference

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import BadArgError
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

DIST_LOGGER = "pyrlang.dist_proto.base_dist_protocol"


def control_numbers(caplog: pytest.LogCaptureFixture) -> set[int]:
    """Numbers of the control messages the node logged at DEBUG."""
    numbers = set()
    for record in caplog.records:
        if record.msg == "Dist msg_t=%s; ctrl_t=%s" and record.args:
            numbers.add(record.args[1][0])  # type: ignore[index]  # (msg, control)
    return numbers


def alias_number(otp: Otp) -> int:
    """The control message a release uses for a message to our alias:
    ALTACT_SIG_SEND (37) since OTP 28, ALIAS_SEND (33) before."""
    return 37 if otp.major >= 28 else 33


async def _next(box: Mailbox) -> Any:
    return await asyncio.wait_for(box.messages_.get(), TIMEOUT)


#
# Real Erlang
#


@pytest.mark.asyncio
async def test_erlang_replies_to_python_alias(
    pair: Pair, otp: Otp, caplog: pytest.LogCaptureFixture
) -> None:
    """A Python process sends a request with its alias; Erlang replies to
    the alias with ``!``."""
    caplog.set_level(logging.DEBUG, logger=DIST_LOGGER)
    await pair.meet()
    box = Mailbox()
    alias = box.alias()
    await pair.node.send(
        sender=box.pid_, receiver=pair.erl_pid, message=(Atom("request"), alias, 7)
    )
    replied = await pair.eval(
        "receive {request, A1, N1} -> A1 ! {reply, N1 * 2}, is_reference(A1) "
        "after 5000 -> timeout end."
    )
    assert replied == "true", pair.erl.log()
    assert await _next(box) == (Atom("reply"), 14)
    assert alias_number(otp) in control_numbers(caplog)


@pytest.mark.asyncio
async def test_python_replies_to_erlang_alias(pair: Pair) -> None:
    """Erlang creates an alias; a Python process sends to it."""
    await pair.meet()
    await pair.eval("A2 = alias().")
    alias = await pair.erl_pid_of("A2")
    assert isinstance(alias, Reference)
    await pair.node.send(
        sender=pair.proc.pid_, receiver=alias, message=(Atom("to_alias"), 1)
    )
    got = await pair.eval("receive {to_alias, X2} -> X2 after 5000 -> timeout end.")
    assert got == "1", pair.erl.log()

    # After unalias/1 Erlang drops the message; one to the pid still arrives.
    assert await pair.eval("unalias(A2).") == "true"
    await pair.node.send(sender=pair.proc.pid_, receiver=alias, message=Atom("late"))
    await pair.node.send(
        sender=pair.proc.pid_, receiver=pair.erl_pid, message=Atom("marker")
    )
    got = await pair.eval(
        "receive M2 when is_atom(M2) -> M2 after 5000 -> timeout end."
    )
    assert got == "marker", pair.erl.log()


@pytest.mark.asyncio
async def test_send_after_unalias(pair: Pair, caplog: pytest.LogCaptureFixture) -> None:
    """A message to a removed alias is dropped without error."""
    await pair.meet()
    box = Mailbox()
    alias = box.alias()
    await pair.node.send(
        sender=box.pid_, receiver=pair.erl_pid, message=(alias, box.pid_)
    )
    await pair.eval("{A3, P3} = receive {R3, Q3} -> {R3, Q3} after 5000 -> no end.")
    assert await pair.eval("A3 ! first, ok.") == "ok"
    assert await _next(box) == Atom("first")

    assert box.unalias(alias) is True
    assert box.unalias(alias) is False
    caplog.clear()
    assert await pair.eval("A3 ! late, P3 ! marker, ok.") == "ok"
    assert await _next(box) == Atom("marker")
    assert box.messages_.empty()
    assert [r for r in caplog.records if r.levelno >= logging.WARNING] == []
    assert await pair.eval("net_adm:ping(node(P3)).") == "pong"


@pytest.mark.asyncio
async def test_alias_of_exited_process(
    pair: Pair, caplog: pytest.LogCaptureFixture
) -> None:
    """The alias dies with its process: later messages are dropped."""
    await pair.meet()
    box = Mailbox()
    alias = box.alias()
    await pair.node.send(sender=box.pid_, receiver=pair.erl_pid, message=alias)
    await pair.eval("A4 = receive R4 when is_reference(R4) -> R4 after 5000 -> no end.")
    box.exit(Atom("done"))
    await eventually(
        lambda: pair.node.where_is_process(box.pid_) is None, "still alive"
    )
    caplog.clear()
    assert await pair.eval("A4 ! too_late, ok.") == "ok"
    assert await pair.eval("net_adm:ping('%s')." % pair.node.node_name_) == "pong"
    assert [r for r in caplog.records if r.levelno >= logging.ERROR] == []
    assert box.messages_.empty()


#
# Local use and a hand-driven peer
#


@pytest.mark.asyncio
async def test_local_alias(py_node: Node) -> None:
    """An alias works between processes of one node, without any peer."""
    box, other = Mailbox(), Mailbox()
    first, second = box.alias(), box.alias()
    assert first != second
    await py_node.send(sender=None, receiver=first, message=1)
    await py_node.send(sender=other.pid_, receiver=second, message=2)
    assert [await _next(box), await _next(box)] == [1, 2]

    assert other.unalias(first) is False  # not its alias
    assert box.unalias(first) is True
    await py_node.send(sender=None, receiver=first, message=3)
    await py_node.send(sender=None, receiver=second, message=4)
    assert await _next(box) == 4
    assert box.messages_.empty()


async def _raw(node: Node, epmd_port: int, peer_flags: int) -> tuple[RawPeer, Pid]:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    name = FakeNode().name
    await peer.handshake_as_initiator(name, peer_flags=peer_flags)
    return peer, Pid(Atom(name), 7, 0, 1)


@pytest.mark.asyncio
@pytest.mark.parametrize("has_flag", [True, False], ids=["ALIAS", "no_flag"])
async def test_what_pyrlang_sends(
    py_node: Node, epmd_port: int, has_flag: bool
) -> None:
    """ALIAS_SEND to a peer with DFLAG_ALIAS; nothing to one without (OTP
    drops such messages too)."""
    peer_flags = PEER_FLAGS | (flags.DFLAG_ALIAS if has_flag else 0)
    peer, remote = await _raw(py_node, epmd_port, peer_flags)
    me = Process(passive=True).pid_
    alias = Reference(remote.node_name_, 1, b"\x00\x00\x00\x01\x00\x00\x00\x02")
    try:
        await py_node.send(sender=me, receiver=alias, message=Atom("a"))
        await py_node.send(sender=me, receiver=remote, message=Atom("b"))
        if has_flag:
            assert await peer.recv_control() == ((33, me, alias), Atom("a"))
        (number, *_), message = await peer.recv_control()
        assert (number, message) == (2, Atom("b"))
        with pytest.raises(BadArgError):
            await py_node.send(sender=None, receiver=alias, message=Atom("c"))
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_alias_messages_from_a_peer(py_node: Node, epmd_port: int) -> None:
    """ALIAS_SEND and ALIAS_SEND_TT are delivered; the sender is not looked
    at; a reference that is no active alias gets nothing."""
    peer, remote = await _raw(py_node, epmd_port, PEER_FLAGS | flags.DFLAG_ALIAS)
    box = Mailbox()
    alias = box.alias()
    removed = box.alias()
    box.unalias(removed)
    nobody = Reference(Atom(py_node.node_name_), py_node.dist_.creation_, b"\0" * 12)
    foreign = Reference(remote.node_name_, 1, b"\x00\x00\x00\x01")
    token = (1, 17, 0, remote, 0)
    try:
        peer.send_control((33, remote, alias), 1)
        peer.send_control((34, remote, alias, token), 2)
        peer.send_control((33, Atom(""), alias), 3)
        peer.send_control((33, remote, removed), Atom("dropped"))
        peer.send_control((33, remote, nobody), Atom("dropped"))
        peer.send_control((33, remote, foreign), Atom("dropped"))
        peer.send_control((33, remote, alias), 4)
        assert [await _next(box) for _ in range(4)] == [1, 2, 3, 4]
        assert box.messages_.empty()
    finally:
        peer.close()
