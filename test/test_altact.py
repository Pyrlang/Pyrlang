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
from typing import Any, Optional

import pytest
from conftest import TIMEOUT, Mailbox, Otp, Pair, eventually
from raw_peer import PEER_FLAGS, FakeNode, RawPeer
from term import Atom, Pid, Reference

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

DIST_LOGGER = "pyrlang.dist_proto.base_dist_protocol"

# Flag bits of ALTACT_SIG_SEND, from erl_dist_protocol.
PRIO, TOKEN, ALIAS, NAME, EXIT = 1, 2, 4, 8, 16

# Erlang: run Expr with a seq_trace token set, then clear it.
TRACED = (
    "seq_trace:set_token(label, 17), seq_trace:set_token(send, true), "
    "%s, seq_trace:set_token([]), ok."
)


@pytest.fixture
def otp28(otp: Otp) -> Otp:
    """Skips on releases that do not have the signal."""
    if otp.major < 28:
        pytest.skip("ALTACT_SIG needs OTP 28")
    return otp


def altact_flags(caplog: pytest.LogCaptureFixture) -> list[int]:
    """Flags of the ALTACT_SIG_SEND messages the node logged at DEBUG."""
    found = []
    for record in caplog.records:
        if record.msg == "Dist msg_t=%s; ctrl_t=%s" and record.args:
            control = record.args[1]  # type: ignore[index]  # (msg, control)
            if control[0] == 37:
                found.append(control[1])
    return found


# A passive process that records each message with its sender.
class SenderBox(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.got_: asyncio.Queue[tuple[Optional[Pid], Any]] = asyncio.Queue()

    def handle_message_from(self, sender: Optional[Pid], msg: Any) -> None:
        self.got_.put_nowait((sender, msg))

    async def next(self) -> tuple[Optional[Pid], Any]:
        return await asyncio.wait_for(self.got_.get(), TIMEOUT)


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


@pytest.mark.asyncio
@pytest.mark.parametrize("traced", [False, True], ids=["plain", "seq_trace"])
async def test_alias_send(
    otp28: Otp, pair: Pair, caplog: pytest.LogCaptureFixture, traced: bool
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


@pytest.mark.asyncio
@pytest.mark.parametrize("traced", [False, True], ids=["plain", "seq_trace"])
async def test_priority_sends(
    otp28: Otp, pair: Pair, caplog: pytest.LogCaptureFixture, traced: bool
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


@pytest.mark.asyncio
@pytest.mark.parametrize("traced", [False, True], ids=["plain", "seq_trace"])
async def test_priority_exit(
    otp28: Otp, pair: Pair, caplog: pytest.LogCaptureFixture, traced: bool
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


async def _raw(node: Node, epmd_port: int, peer_flags: int) -> tuple[RawPeer, Pid]:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    name = FakeNode().name
    await peer.handshake_as_initiator(name, peer_flags=peer_flags)
    return peer, Pid(Atom(name), 7, 0, 1)


@pytest.mark.asyncio
async def test_every_message_form_is_delivered(py_node: Node, epmd_port: int) -> None:
    """To a pid, a name and an alias, with and without priority and token;
    reserved flag bits and further tuple elements are ignored, as OTP's
    dist.c says they must be."""
    peer, remote = await _raw(py_node, epmd_port, PEER_FLAGS)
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
    peer, remote = await _raw(py_node, epmd_port, PEER_FLAGS)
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
    peer, remote = await _raw(py_node, epmd_port, peer_flags)
    me = Process(passive=True).pid_
    alias = Reference(remote.node_name_, 1, b"\x00\x00\x00\x01\x00\x00\x00\x02")
    try:
        await py_node.send(sender=me, receiver=alias, message=Atom("a"))
        assert await peer.recv_control() == ((37, ALIAS, me, alias), Atom("a"))
    finally:
        peer.close()
