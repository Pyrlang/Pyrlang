"""Handshake statuses: ``ok``, ``ok_simultaneous``, ``nok``, ``not_allowed``,
``alive`` and its ``true``/``false`` answer (plan step PYRL-04).

Real Erlang nodes of every matrix release where OTP can produce the case: a
second connection from the same node name, both nodes connecting at once, a
node with another cookie. Hand-driven sockets (``raw_peer``) for the rest,
through the node's real listening port.
"""

import asyncio
from collections.abc import AsyncIterator
from typing import Any

import pytest
import pytest_asyncio
from conftest import (
    TIMEOUT,
    ErlNode,
    ErlNodes,
    Mailbox,
    Otp,
    unique_name,
    xfail_from_otp_26,
)
from raw_peer import PEER_FLAGS, FakeNode, RawPeer, challenge_packet, name_packet
from term import Atom

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import (
    ConnectionNotAllowedError,
    DistributionError,
    SimultaneousConnectError,
)
from pyrlang.node import Node

pytestmark = pytest.mark.erlang

# An Erlang process that answers {From, M} with {echo, M}.
ECHO = (
    "register(echo, spawn(fun Loop() -> "
    "receive {From, M} -> From ! {echo, M}, Loop() end end))."
)


async def _dist_port(node: Node, epmd_port: int) -> int:
    """Where the node listens, as EPMD tells any peer."""
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    return found[1]


async def _connect(node: Node, epmd_port: int) -> RawPeer:
    return await RawPeer.connect(await _dist_port(node, epmd_port))


def _send(node: Node, peer_name: str, message: Any = 1) -> asyncio.Task[None]:
    """Send ``message`` to ``x`` on ``peer_name``; connects if needed."""
    return asyncio.create_task(
        node.send(sender=None, receiver=(Atom(peer_name), Atom("x")), message=message)
    )


@pytest_asyncio.fixture
async def fake_node(epmd_port: int) -> AsyncIterator[FakeNode]:
    """A raw-socket node registered in EPMD; its name is greater than the
    Pyrlang node's (``raw...`` > ``py...``)."""
    node = FakeNode()
    try:
        await node.start(epmd_port)
        yield node
    finally:
        node.stop()


#
# Acceptor: the peer's flags
#


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "missing",
    [flags.DFLAG_BIT_BINARIES, flags.DFLAG_HANDSHAKE_23, flags.DFLAG_V4_NC],
    ids=["BIT_BINARIES", "HANDSHAKE_23", "V4_NC"],
)
async def test_missing_compulsory_dflags(
    py_node: Node, epmd_port: int, missing: int
) -> None:
    # From erl_distribution_wb_SUITE:missing_compulsory_dflags
    peer = await _connect(py_node, epmd_port)
    try:
        peer.send(name_packet(FakeNode().name, flags.DFLAGS_MANDATORY & ~missing))
        assert await peer.recv() == b"snot_allowed"
        assert await peer.closed_by_node()
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_dflag_mandatory_25(py_node: Node, epmd_port: int) -> None:
    # From erl_distribution_wb_SUITE:dflag_mandatory_25
    peer = await _connect(py_node, epmd_port)
    try:
        only = flags.DFLAG_MANDATORY_25_DIGEST | flags.MANDATORY_DFLAGS_26
        peer.send(name_packet(FakeNode().name, only))
        assert await peer.recv() == b"sok"
    finally:
        peer.close()


#
# Acceptor: a second connection from a connected node (status alive)
#


@pytest.mark.asyncio
async def test_alive_true_replaces_connection(py_node: Node, epmd_port: int) -> None:
    # From erl_distribution_wb_SUITE:whitebox (pending_up_md5, second connection)
    name = FakeNode().name
    first = await _connect(py_node, epmd_port)
    second = await _connect(py_node, epmd_port)
    try:
        await first.handshake_as_initiator(name)
        second.send(name_packet(name))
        assert await second.recv() == b"salive"
        second.send(b"strue")
        await second.answer_challenge()
        assert await first.closed_by_node()
        # The node now talks to that name over the second connection.
        await py_node.send(sender=None, receiver=(Atom(name), Atom("x")), message=2)
        assert await second.recv_reg_send() == ("x", 2)
    finally:
        first.close()
        second.close()


@pytest.mark.asyncio
@pytest.mark.parametrize("answer", [b"sfalse", b"sok", b"s", b"strue\x00"])
async def test_alive_not_confirmed_keeps_connection(
    py_node: Node, epmd_port: int, answer: bytes
) -> None:
    """Anything but ``true`` closes the second connection only."""
    name = FakeNode().name
    first = await _connect(py_node, epmd_port)
    second = await _connect(py_node, epmd_port)
    try:
        await first.handshake_as_initiator(name)
        second.send(name_packet(name))
        assert await second.recv() == b"salive"
        second.send(answer)
        assert await second.closed_by_node()
        await py_node.send(sender=None, receiver=(Atom(name), Atom("x")), message=3)
        assert await first.recv_reg_send() == ("x", 3)
    finally:
        first.close()
        second.close()


@pytest.mark.asyncio
async def test_alive_with_wrong_cookie_keeps_connection(
    py_node: Node, epmd_port: int
) -> None:
    """``true`` alone does not replace a connection: the cookie decides."""
    name = FakeNode().name
    first = await _connect(py_node, epmd_port)
    second = await _connect(py_node, epmd_port)
    try:
        await first.handshake_as_initiator(name)
        second.send(name_packet(name))
        assert await second.recv() == b"salive"
        second.send(b"strue")
        _, challenge, _, _ = await second.recv_challenge()
        second.send(b"r" + bytes(4) + bytes(16))
        assert await second.closed_by_node()
        await py_node.send(sender=None, receiver=(Atom(name), Atom("x")), message=4)
        assert await first.recv_reg_send() == ("x", 4)
    finally:
        first.close()
        second.close()


#
# Initiator: each status the acceptor can send
#


@pytest.mark.asyncio
@pytest.mark.parametrize("status", [b"sok", b"sok_simultaneous"])
async def test_status_ok(py_node: Node, fake_node: FakeNode, status: bytes) -> None:
    sending = _send(py_node, fake_node.name, 5)
    peer = await fake_node.accept()
    assert await peer.handshake_as_acceptor(fake_node.name, status=status) == (
        py_node.node_name_
    )
    assert await peer.recv_reg_send() == ("x", 5)
    await asyncio.wait_for(sending, TIMEOUT)


@pytest.mark.asyncio
async def test_status_alive_is_answered_true(
    py_node: Node, fake_node: FakeNode
) -> None:
    """The node has no connection to the peer, so the peer's old one is dead."""
    sending = _send(py_node, fake_node.name, 6)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"salive")
    assert await peer.recv() == b"strue"
    await peer.challenge_initiator(fake_node.name)
    assert await peer.recv_reg_send() == ("x", 6)
    await asyncio.wait_for(sending, TIMEOUT)


@pytest.mark.asyncio
async def test_status_not_allowed(py_node: Node, fake_node: FakeNode) -> None:
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"snot_allowed")
    with pytest.raises(ConnectionNotAllowedError, match="not_allowed"):
        await asyncio.wait_for(sending, TIMEOUT)
    assert await peer.closed_by_node()


@pytest.mark.asyncio
@pytest.mark.parametrize("status", [b"snamed:\x00\x03a@b\x00\x00\x00\x01", b"strue"])
async def test_status_unexpected(
    py_node: Node, fake_node: FakeNode, status: bytes
) -> None:
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(status)
    with pytest.raises(DistributionError, match="not expected"):
        await asyncio.wait_for(sending, TIMEOUT)
    assert await peer.closed_by_node()


@pytest.mark.asyncio
async def test_status_nok_then_peer_connects(
    py_node: Node, epmd_port: int, fake_node: FakeNode
) -> None:
    """``nok``: the peer's own connection is the one to use; what was being
    sent goes over it."""
    sending = _send(py_node, fake_node.name, 7)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"snok")
    assert await peer.closed_by_node()
    incoming = await _connect(py_node, epmd_port)
    try:
        # The node still wants this peer, so net_kernel's rule for a pending
        # connection applies: the greater name's connection is taken over.
        incoming.send(name_packet(fake_node.name))
        assert await incoming.recv() == b"sok_simultaneous"
        await incoming.answer_challenge()
        assert await incoming.recv_reg_send() == ("x", 7)
        await asyncio.wait_for(sending, TIMEOUT)
    finally:
        incoming.close()


@pytest.mark.asyncio
async def test_status_nok_and_peer_never_connects(
    py_node: Node, fake_node: FakeNode
) -> None:
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"snok")
    with pytest.raises(SimultaneousConnectError):
        await asyncio.wait_for(sending, TIMEOUT)


@pytest.mark.asyncio
async def test_acceptor_without_mandatory_flags(
    py_node: Node, fake_node: FakeNode
) -> None:
    """The initiator checks the acceptor's flags too (``check_dflags``)."""
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"sok")
    weak = PEER_FLAGS & ~flags.DFLAG_MANDATORY_25_DIGEST & ~flags.DFLAG_UTF8_ATOMS
    peer.send(challenge_packet(fake_node.name, 7, weak))
    with pytest.raises(DistributionError, match="DFLAG_UTF8_ATOMS"):
        await asyncio.wait_for(sending, TIMEOUT)
    assert await peer.closed_by_node()


@pytest.mark.asyncio
async def test_challenge_from_another_node(py_node: Node, fake_node: FakeNode) -> None:
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"sok")
    peer.send(challenge_packet("someone_else@127.0.0.1", 7))
    with pytest.raises(DistributionError, match="someone_else"):
        await asyncio.wait_for(sending, TIMEOUT)
    assert await peer.closed_by_node()


@pytest.mark.asyncio
async def test_unknown_node_raises(py_node: Node) -> None:
    """A node EPMD does not know is an error, not an endless wait."""
    with pytest.raises(Exception, match="not known to EPMD"):
        await asyncio.wait_for(
            py_node.send(
                sender=None,
                receiver=(Atom(unique_name("nobody")), Atom("x")),
                message=1,
            ),
            TIMEOUT,
        )


#
# Simultaneous connect: the connection started by the greater name survives
#


@pytest.mark.asyncio
async def test_simultaneous_peer_name_greater(
    py_node: Node, epmd_port: int, fake_node: FakeNode
) -> None:
    # From erl_distribution_wb_SUITE:whitebox (simultaneous_md5, OurName > Node)
    assert fake_node.name > py_node.node_name_
    sending = _send(py_node, fake_node.name, 8)
    outgoing = await fake_node.accept()
    await outgoing.recv_name()  # and no answer: the node's attempt is pending
    incoming = await _connect(py_node, epmd_port)
    try:
        incoming.send(name_packet(fake_node.name))
        assert await incoming.recv() == b"sok_simultaneous"
        assert await outgoing.closed_by_node()
        await incoming.answer_challenge()
        assert await incoming.recv_reg_send() == ("x", 8)
        await asyncio.wait_for(sending, TIMEOUT)
    finally:
        incoming.close()


@pytest.mark.asyncio
async def test_simultaneous_peer_name_smaller(py_node: Node, epmd_port: int) -> None:
    # From erl_distribution_wb_SUITE:whitebox (simultaneous_md5, OurName < Node)
    fake_node = FakeNode("a")
    assert fake_node.name < py_node.node_name_
    incoming = None
    try:
        await fake_node.start(epmd_port)
        sending = _send(py_node, fake_node.name, 9)
        outgoing = await fake_node.accept()
        await outgoing.recv_name()
        incoming = await _connect(py_node, epmd_port)
        incoming.send(name_packet(fake_node.name))
        assert await incoming.recv() == b"snok"
        assert await incoming.closed_by_node()
        outgoing.send(b"sok_simultaneous")
        await outgoing.challenge_initiator(fake_node.name)
        assert await outgoing.recv_reg_send() == ("x", 9)
        await asyncio.wait_for(sending, TIMEOUT)
    finally:
        if incoming is not None:
            incoming.close()
        fake_node.stop()


@pytest.mark.asyncio
async def test_two_senders_share_one_connection(
    py_node: Node, fake_node: FakeNode
) -> None:
    """Two sends to a node that is not connected yet make one connection."""
    first = _send(py_node, fake_node.name, 10)
    second = _send(py_node, fake_node.name, 11)
    peer = await fake_node.accept()
    await peer.handshake_as_acceptor(fake_node.name)
    got = sorted([await peer.recv_reg_send(), await peer.recv_reg_send()])
    assert got == [("x", 10), ("x", 11)]
    await asyncio.wait_for(asyncio.gather(first, second), TIMEOUT)
    assert fake_node.connections_.empty()


@pytest.mark.asyncio
async def test_reconnects_after_peer_closed(py_node: Node, fake_node: FakeNode) -> None:
    """A connection the peer closed is forgotten: the next send connects
    again instead of writing into the dead one."""
    first_send = _send(py_node, fake_node.name, 12)
    peer = await fake_node.accept()
    await peer.handshake_as_acceptor(fake_node.name)
    assert await peer.recv_reg_send() == ("x", 12)
    await asyncio.wait_for(first_send, TIMEOUT)
    peer.close()
    await peer.writer_.wait_closed()
    await asyncio.sleep(0.2)  # let the node see the close
    second_send = _send(py_node, fake_node.name, 13)
    again = await fake_node.accept()
    await again.handshake_as_acceptor(fake_node.name)
    assert await again.recv_reg_send() == ("x", 13)
    await asyncio.wait_for(second_send, TIMEOUT)


#
# With real Erlang nodes
#


@pytest.mark.asyncio
async def test_same_node_name_connects_twice(
    otp: Otp,
    erl_node: ErlNode,
    erl_nodes: ErlNodes,
    py_node: Node,
    request: pytest.FixtureRequest,
) -> None:
    """A second Erlang node with the name of a connected one (it does not
    listen, so EPMD does not refuse it) is told ``alive``, answers ``true``
    and takes the connection over."""
    xfail_from_otp_26(otp, request)
    ping = "net_adm:ping('%s')." % py_node.node_name_
    assert await asyncio.to_thread(erl_node.eval, ping) == "pong", erl_node.log()

    twin = await asyncio.to_thread(
        erl_nodes.start, erl_node.name, args=("-dist_listen", "false")
    )
    twin.eval(ECHO)
    assert await asyncio.to_thread(twin.eval, ping) == "pong", twin.log()

    # The first node lost its connection; the name now leads to the twin.
    connected = "lists:member('%s', nodes(connected))." % py_node.node_name_
    deadline = asyncio.get_running_loop().time() + TIMEOUT
    while await asyncio.to_thread(erl_node.eval, connected) != "false":
        assert asyncio.get_running_loop().time() < deadline, erl_node.log()
        await asyncio.sleep(0.1)
    mailbox = Mailbox()
    await py_node.send(
        sender=mailbox.pid_,
        receiver=(Atom(twin.name), Atom("echo")),
        message=(mailbox.pid_, Atom("twin")),
    )
    reply = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
    assert reply == (Atom("echo"), Atom("twin")), twin.log()


@pytest.mark.asyncio
async def test_both_sides_connect_at_once(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """Erlang pings Pyrlang while Pyrlang sends to Erlang: whichever
    connection survives, both get their answer."""
    xfail_from_otp_26(otp, request)
    erl_node.eval(ECHO)
    mailbox = Mailbox()
    ping = asyncio.to_thread(erl_node.eval, "net_adm:ping('%s')." % py_node.node_name_)
    send = py_node.send(
        sender=mailbox.pid_,
        receiver=(Atom(erl_node.name), Atom("echo")),
        message=(mailbox.pid_, Atom("both")),
    )
    pong, _ = await asyncio.wait_for(asyncio.gather(ping, send), TIMEOUT)
    assert pong == "pong", erl_node.log()
    reply = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
    assert reply == (Atom("echo"), Atom("both")), erl_node.log()


@pytest.mark.asyncio
async def test_wrong_cookie(erl_nodes: ErlNodes, py_node: Node) -> None:
    """A node with another cookie gets no connection, in either direction.
    (OTP 26-29 refuse Pyrlang before the cookie matters, until PYRL-08.)"""
    stranger = await asyncio.to_thread(erl_nodes.start, None, "ANOTHER_COOKIE")
    ping = "net_adm:ping('%s')." % py_node.node_name_
    assert await asyncio.to_thread(stranger.eval, ping) == "pang", stranger.log()
    with pytest.raises(DistributionError):
        await asyncio.wait_for(
            py_node.send(
                sender=None, receiver=(Atom(stranger.name), Atom("x")), message=1
            ),
            TIMEOUT,
        )
    connected = "lists:member('%s', nodes(connected))." % py_node.node_name_
    assert await asyncio.to_thread(stranger.eval, connected) == "false"
