"""Alternate action signals, ``ALTACT_SIG_SEND`` (plan step PYRL-14).

With real Erlang, OTP 28 and newer (older releases do not have the
signal): messages to an alias, priority messages (``erlang:send/3`` with
``[priority]``) to a pid, a registered name and an alias, and a priority
exit signal, each also from a process with a ``seq_trace`` token. A
hand-driven peer sends every flag combination, reserved flag bits and a
longer tuple, and shows what Pyrlang sends.
"""

import asyncio
import logging

import pytest
from conftest import (
    DIST_LOGGER,
    TIMEOUT,
    TRACED,
    Mailbox,
    Pair,
    SenderBox,
    control_messages,
    eventually,
)
from raw_peer import PEER_FLAGS, connect_peer
from term import Atom, Reference

from pyrlang.dist_proto import flags
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# The signal exists since OTP 28; older releases cannot send it.
needs_altact = pytest.mark.otp(min=28, reason="ALTACT_SIG")

# Flag bits of ALTACT_SIG_SEND, from erl_dist_protocol.
PRIO, TOKEN, ALIAS, NAME, EXIT = 1, 2, 4, 8, 16


def altact_flags(caplog: pytest.LogCaptureFixture) -> list[int]:
    """Flags of the ALTACT_SIG_SEND messages the node logged at DEBUG."""
    return [c[1] for c in control_messages(caplog) if c[0] == 37]


async def _introduce(pair: Pair, box: SenderBox) -> Reference:
    """Erlang binds ``A`` to a new alias of ``box`` and ``P`` to its pid."""
    alias = box.alias()
    pair.node.register_name(box, Atom("prio"))
    await pair.node.send(
        sender=box.pid_, receiver=pair.erl_pid, message=(alias, box.pid_)
    )
    bound = await pair.eval(
        "{A, P} = receive {R0, Q0} when is_reference(R0) -> {R0, Q0} "
        "after 5000 -> no end, ok."
    )
    assert bound == "ok", pair.erl.log()
    return alias


#
# Real Erlang, OTP 28+
#


@needs_altact
@pytest.mark.asyncio
@pytest.mark.parametrize("traced", [False, True], ids=["plain", "seq_trace"])
async def test_alias_send(
    pair: Pair, caplog: pytest.LogCaptureFixture, traced: bool
) -> None:
    """OTP 28+ sends a message for an alias as ALTACT_SIG_SEND."""
    caplog.set_level(logging.DEBUG, logger=DIST_LOGGER)
    await pair.meet()
    box = SenderBox()
    await _introduce(pair, box)
    expr = "A ! {to_alias, 1}"
    result = await pair.eval(TRACED % expr if traced else expr + ", ok.")
    assert result == "ok", pair.erl.log()
    assert await box.next() == (pair.erl_pid, (Atom("to_alias"), 1))
    assert altact_flags(caplog) == [ALIAS | (TOKEN if traced else 0)]


@needs_altact
@pytest.mark.asyncio
@pytest.mark.parametrize("traced", [False, True], ids=["plain", "seq_trace"])
async def test_priority_sends(
    pair: Pair, caplog: pytest.LogCaptureFixture, traced: bool
) -> None:
    """Priority messages to a pid, a registered name and an alias arrive
    (as ordinary messages: Pyrlang has no priority)."""
    caplog.set_level(logging.DEBUG, logger=DIST_LOGGER)
    await pair.meet()
    box = SenderBox()
    await _introduce(pair, box)
    expr = (
        "erlang:send(P, {to_pid, 1}, [priority]), "
        "erlang:send({prio, '%s'}, {to_name, 2}, [priority]), "
        "erlang:send(A, {to_alias, 3}, [priority])" % pair.node.node_name_
    )
    result = await pair.eval(TRACED % expr if traced else expr + ", ok.")
    assert result == "ok", pair.erl.log()
    got = [await box.next() for _ in range(3)]
    assert got == [
        (pair.erl_pid, (Atom("to_pid"), 1)),
        (pair.erl_pid, (Atom("to_name"), 2)),
        (pair.erl_pid, (Atom("to_alias"), 3)),
    ]
    token = TOKEN if traced else 0
    assert altact_flags(caplog) == [
        PRIO | token,
        PRIO | NAME | token,
        PRIO | ALIAS | token,
    ]


@needs_altact
@pytest.mark.asyncio
@pytest.mark.parametrize("traced", [False, True], ids=["plain", "seq_trace"])
async def test_priority_exit(
    pair: Pair, caplog: pytest.LogCaptureFixture, traced: bool
) -> None:
    """``exit(Pid, Reason, [priority])`` ends a Python process."""
    caplog.set_level(logging.DEBUG, logger=DIST_LOGGER)
    await pair.meet()
    expr = "erlang:exit(Py, prio_reason, [priority])"
    result = await pair.eval(TRACED % expr if traced else expr + ", ok.")
    assert result == "ok", pair.erl.log()
    assert await pair.py_exit_reason() == Atom("prio_reason")
    # OTP puts no token into an exit signal of this kind (dist.c).
    assert altact_flags(caplog) == [PRIO | EXIT]


#
# Hand-driven peer
#


@pytest.mark.asyncio
async def test_every_message_form_is_delivered(py_node: Node, epmd_port: int) -> None:
    """To a pid, a name and an alias, with and without priority and token;
    reserved flag bits and further tuple elements are ignored, as OTP's
    dist.c says they must be."""
    peer, remote = await connect_peer(py_node, epmd_port, PEER_FLAGS)
    box = SenderBox()
    py_node.register_name(box, Atom("box"))
    alias = box.alias()
    token = (1, 17, 0, remote, 0)
    sent = 0
    try:
        for prio in (0, PRIO):
            for kind, to in ((0, box.pid_), (NAME, Atom("box")), (ALIAS, alias)):
                peer.send_control((37, prio | kind, remote, to), sent)
                peer.send_control(
                    (37, prio | kind | TOKEN, remote, to, token), sent + 1
                )
                sent += 2
        peer.send_control((37, 32 | 64 | 128, remote, box.pid_), sent)
        peer.send_control((37, (1 << 70) | ALIAS, remote, alias), sent + 1)
        peer.send_control((37, 0, remote, box.pid_, token, Atom("future")), sent + 2)
        sent += 3
        got = [await box.next() for _ in range(sent)]
        assert got == [(remote, n) for n in range(sent)]
        # Nobody by that name, nobody behind that reference: dropped.
        peer.send_control((37, NAME, remote, Atom("nobody")), Atom("lost"))
        peer.send_control(
            (37, ALIAS, remote, Reference(remote.node_name_, 1, b"\0" * 4)), 0
        )
        peer.send_control((37, 0, remote, box.pid_), Atom("last"))
        assert await box.next() == (remote, Atom("last"))
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_exit_signals(py_node: Node, epmd_port: int) -> None:
    """An exit signal to a pid, an alias and a name ends that process; the
    data after the control message is the reason."""
    peer, remote = await connect_peer(py_node, epmd_port, PEER_FLAGS)
    by_pid, by_alias, by_name, by_token, bystander = (
        Process(passive=True) for _ in range(5)
    )
    down = Mailbox()
    for proc in (by_pid, by_alias, by_name, by_token):
        py_node.monitor_process(origin_pid=down.pid_, target=proc.pid_)
    py_node.register_name(by_name, Atom("by_name"))
    py_node.register_name(bystander, Atom("bystander"))
    token = (1, 17, 0, remote, 0)
    try:
        peer.send_control((37, EXIT, remote, by_pid.pid_), Atom("r1"))
        peer.send_control(
            (37, EXIT | ALIAS | PRIO, remote, by_alias.alias()), Atom("r2")
        )
        peer.send_control((37, EXIT | NAME, remote, Atom("by_name")), Atom("r3"))
        peer.send_control(
            (37, EXIT | TOKEN, remote, by_token.pid_, token), (Atom("r4"), 4)
        )
        # Nobody there: ignored.
        peer.send_control((37, EXIT | NAME, remote, Atom("nobody")), Atom("lost"))
        gone = {}
        for _ in range(4):
            message = await asyncio.wait_for(down.messages_.get(), TIMEOUT)
            gone[message[3]] = message[4]
        assert gone == {
            by_pid.pid_: Atom("r1"),
            by_alias.pid_: Atom("r2"),
            by_name.pid_: Atom("r3"),
            by_token.pid_: (Atom("r4"), 4),
        }
        await eventually(
            lambda: py_node.where_is_process(by_token.pid_) is None, "still alive"
        )
        assert py_node.where_is_process(bystander.pid_) is bystander
    finally:
        peer.close()


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "more_flags", [0, flags.DFLAG_ALIAS], ids=["ALTACT_SIG", "ALTACT_SIG+ALIAS"]
)
async def test_what_pyrlang_sends(
    py_node: Node, epmd_port: int, more_flags: int
) -> None:
    """A message to an alias goes as ALTACT_SIG_SEND with the alias flag to
    a peer that has DFLAG_ALTACT_SIG (ALIAS_SEND goes away in OTP 30)."""
    peer_flags = PEER_FLAGS | flags.DFLAG_ALTACT_SIG | more_flags
    peer, remote = await connect_peer(py_node, epmd_port, peer_flags)
    me = Process(passive=True).pid_
    alias = Reference(remote.node_name_, 1, b"\x00\x00\x00\x01\x00\x00\x00\x02")
    try:
        await py_node.send(sender=me, receiver=alias, message=Atom("a"))
        assert await peer.recv_control() == ((37, ALIAS, me, alias), Atom("a"))
    finally:
        peer.close()
