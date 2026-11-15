"""The distribution handshake, version 6 (plan step PYRL-03).

Handshakes with real Erlang nodes of every matrix release, in both
directions, are in ``test_interop_ping.py``. Here are the raw-socket cases,
through the node's real listening port (found through EPMD), for input OTP
will not send: the hand-built packets of ``erl_distribution_wb_SUITE``, a
node name outside ASCII, trailing bytes after the name, and truncated
messages.
"""

import asyncio
import struct
from collections.abc import AsyncIterator

import pytest
import pytest_asyncio
from conftest import TIMEOUT, Mailbox
from raw_peer import (
    PEER_FLAGS,
    FakeNode,
    RawPeer,
    challenge_packet,
    digest,
    name_packet,
)
from term import Atom, Pid, codec

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import EPMDConnectionError
from pyrlang.node import Node

pytestmark = pytest.mark.erlang


async def _dist_port(node: Node, epmd_port: int) -> int:
    """Where the node listens, as EPMD tells any peer."""
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    return found[1]


@pytest_asyncio.fixture
async def fake_node(epmd_port: int) -> AsyncIterator[FakeNode]:
    """A raw-socket node registered in EPMD, speaking version 6."""
    node = FakeNode()
    try:
        await node.start(epmd_port)
        yield node
    finally:
        node.stop()


async def _assert_still_accepts(node: Node, epmd_port: int) -> None:
    """A complete handshake with a new connection still works, and a message
    sent over it arrives."""
    mailbox = Mailbox()
    node.register_name(mailbox, Atom("still_here"))
    peer = await RawPeer.connect(await _dist_port(node, epmd_port))
    try:
        name = FakeNode().name
        await peer.handshake_as_initiator(name)
        sender = Pid(node_name=Atom(name), id=1, serial=0, creation=1)
        control = (6, sender, Atom(""), Atom("still_here"))  # REG_SEND
        message = (Atom("hello"), 1)
        peer.send(
            b"p" + codec.term_to_binary(control) + codec.term_to_binary(message), 4
        )
        assert await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT) == message
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_whitebox_incoming(py_node: Node, epmd_port: int) -> None:
    # From erl_distribution_wb_SUITE:whitebox (pending_up_md5, first connection)
    peer = await RawPeer.connect(await _dist_port(py_node, epmd_port))
    try:
        node_flags, creation, name = await peer.handshake_as_initiator(FakeNode().name)
        assert name == py_node.node_name_
        assert node_flags & flags.DFLAG_HANDSHAKE_23
        assert node_flags == py_node.node_opts_.dflags_
        assert creation == py_node.dist_.creation_
    finally:
        peer.close()
    await _assert_still_accepts(py_node, epmd_port)


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "prefix, tail",
    [("", b"\x00trailing"), ("\u00e9\u00ff", b"")],
    ids=["trailing_bytes", "latin1"],
)
async def test_peer_name(
    py_node: Node, epmd_port: int, prefix: str, tail: bytes
) -> None:
    """Bytes after the Name field are ignored, and the name is Latin-1 as in
    ``dist_util:recv_name`` (``list_to_atom`` of the bytes)."""
    mailbox = Mailbox()
    py_node.register_name(mailbox, Atom("box"))
    peer = await RawPeer.connect(await _dist_port(py_node, epmd_port))
    try:
        name = prefix + FakeNode().name
        await peer.handshake_as_initiator(name, name_tail=tail)
        # The node knows the peer under exactly this name: a message sent to
        # the name comes back over this connection.
        sender = Pid(node_name=Atom(name), id=1, serial=0, creation=1)
        peer.send(
            b"p"
            + codec.term_to_binary((6, sender, Atom(""), Atom("box")))
            + codec.term_to_binary(Atom("ping")),
            4,
        )
        assert await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT) == Atom("ping")
        await py_node.send(
            sender=mailbox.pid_,
            receiver=(Atom(name), Atom("anyone")),
            message=Atom("pong"),
        )
        packet = await peer.recv_message()
        control, tail = codec.binary_to_term(packet[1:])
        assert control[0] == 6 and control[3] == Atom("anyone")
        assert codec.binary_to_term(tail)[0] == Atom("pong")
    finally:
        peer.close()


_GOOD_NAME = name_packet("raw_cut@127.0.0.1")

BAD_NAMES = {
    "empty": b"",
    "tag_only": b"N",
    "flags_cut": _GOOD_NAME[:6],
    "creation_cut": _GOOD_NAME[:11],
    "nlen_cut": _GOOD_NAME[:14],
    "no_name": _GOOD_NAME[:15],
    "name_cut": _GOOD_NAME[:-1],
    "version_5": b"n" + struct.pack(">HI", 5, PEER_FLAGS & 0xFFFFFFFF) + b"a@b",
    "no_at": name_packet("nohost"),
    "no_host": name_packet("name@"),
    "no_alive": name_packet("@host"),
    "two_ats": name_packet("a@b@c"),
    "wrong_tag": b"s" + _GOOD_NAME[1:],
}


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(BAD_NAMES))
async def test_bad_name_message(py_node: Node, epmd_port: int, case: str) -> None:
    peer = await RawPeer.connect(await _dist_port(py_node, epmd_port))
    try:
        peer.send(BAD_NAMES[case])
        assert await peer.closed_by_node()
    finally:
        peer.close()
    await _assert_still_accepts(py_node, epmd_port)


BAD_REPLIES = {
    "empty": b"",
    "tag_only": b"r",
    "challenge_cut": b"r\x00\x00",
    "no_digest": b"r\x00\x00\x00\x01",
    "digest_cut": b"r\x00\x00\x00\x01" + bytes(15),
    "digest_long": b"r\x00\x00\x00\x01" + bytes(17),
    "wrong_tag": b"a" + bytes(20),
}


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(BAD_REPLIES))
async def test_bad_challenge_reply(py_node: Node, epmd_port: int, case: str) -> None:
    peer = await RawPeer.connect(await _dist_port(py_node, epmd_port))
    try:
        peer.send(name_packet(FakeNode().name))
        assert await peer.recv() == b"sok"
        _, challenge, _, _ = await peer.recv_challenge()
        reply = BAD_REPLIES[case]
        if len(reply) >= 21:  # complete: make the digest itself right
            reply = reply[:5] + digest(challenge) + reply[21:]
        peer.send(reply)
        assert await peer.closed_by_node()
    finally:
        peer.close()
    await _assert_still_accepts(py_node, epmd_port)


def _send_to(node: Node, peer_name: str) -> asyncio.Task[None]:
    """Make the node connect to ``peer_name`` by sending it a message."""
    return asyncio.create_task(
        node.send(sender=None, receiver=(Atom(peer_name), Atom("x")), message=1)
    )


async def _cancel(task: asyncio.Task[None]) -> None:
    task.cancel()
    await asyncio.gather(task, return_exceptions=True)


@pytest.mark.asyncio
async def test_whitebox_outgoing(
    py_node: Node, epmd_port: int, fake_node: FakeNode
) -> None:
    # From erl_distribution_wb_SUITE:whitebox (simultaneous_md5, socket B:
    # the node under test connects to the hand-driven one)
    sending = _send_to(py_node, fake_node.name)
    try:
        peer = await fake_node.accept()
        assert await peer.handshake_as_acceptor(fake_node.name) == py_node.node_name_
        control, tail = codec.binary_to_term((await peer.recv_message())[1:])
        assert control[0] == 6 and control[3] == Atom("x")
        assert codec.binary_to_term(tail)[0] == 1
    finally:
        await _cancel(sending)


# Stands for the hand-driven node's own name in the packets below.
_NAME = "the_fake_node@127.0.0.1"
_GOOD_CHALLENGE = challenge_packet(_NAME, 7)

# What the hand-driven acceptor sends after the name message: the packets up
# to and including the bad one.
BAD_FROM_ACCEPTOR = {
    "status_empty": [b""],
    "status_tag_only": [b"s"],
    "status_unknown": [b"sokay"],
    "status_wrong_tag": [b"N" + bytes(20)],
    "challenge_empty": [b"sok", b""],
    "challenge_tag_only": [b"sok", b"N"],
    "challenge_flags_cut": [b"sok", _GOOD_CHALLENGE[:8]],
    "challenge_cut": [b"sok", _GOOD_CHALLENGE[:12]],
    "challenge_nlen_cut": [b"sok", _GOOD_CHALLENGE[:18]],
    "challenge_name_cut": [b"sok", _GOOD_CHALLENGE[:-1]],
    "challenge_bad_name": [b"sok", challenge_packet("nohost", 7)],
    "challenge_version_5": [b"sok", b"n" + struct.pack(">HII", 5, 0, 7) + b"a@b"],
    "ack_empty": [b"sok", _GOOD_CHALLENGE, b""],
    "ack_tag_only": [b"sok", _GOOD_CHALLENGE, b"a"],
    "ack_cut": [b"sok", _GOOD_CHALLENGE, b"a" + bytes(15)],
    "ack_long": [b"sok", _GOOD_CHALLENGE, b"a" + bytes(17)],
    "ack_wrong_tag": [b"sok", _GOOD_CHALLENGE, b"r" + bytes(16)],
}


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(BAD_FROM_ACCEPTOR))
async def test_bad_message_from_acceptor(
    py_node: Node, epmd_port: int, fake_node: FakeNode, case: str
) -> None:
    sending = _send_to(py_node, fake_node.name)
    try:
        peer = await fake_node.accept()
        assert (await peer.recv())[:1] == b"N"
        for packet in BAD_FROM_ACCEPTOR[case]:
            raw_name = fake_node.name.encode("latin-1")
            head, name, tail = packet.partition(_NAME.encode("latin-1"))
            if name:  # the Nlen field precedes the name
                head = head[:-2] + struct.pack(">H", len(raw_name))
                packet = head + raw_name + tail
            peer.send(packet)
        assert await peer.closed_by_node()
    finally:
        await _cancel(sending)
    await _assert_still_accepts(py_node, epmd_port)


@pytest.mark.asyncio
async def test_peer_with_version_5_only(py_node: Node, epmd_port: int) -> None:
    """A node registered in EPMD with highest version 5 is refused before
    any connection, with an error that says why."""
    old = FakeNode()
    try:
        await old.start(epmd_port, highest=5, lowest=5)
        with pytest.raises(EPMDConnectionError, match="version 6"):
            await py_node.send(
                sender=None, receiver=(Atom(old.name), Atom("x")), message=1
            )
        assert old.connections_.empty()
    finally:
        old.stop()
