"""Dynamic node names (plan step PYRL-19): a node created without a name
asks the first node it connects to for one (``DFLAG_NAME_ME``, status
``named:``), like ``erl -name undefined``.
"""

import asyncio
import struct
from collections.abc import AsyncIterator
from typing import Any

import pytest
import pytest_asyncio
from conftest import COOKIE, TIMEOUT, ErlNode, Mailbox
from raw_peer import FakeNode, RawPeer
from term import Atom

from pyrlang.dist_proto import flags
from pyrlang.errors import DistributionError, NodeException
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# The creation the hand-driven peers give out.
CREATION = 0x01020304


@pytest_asyncio.fixture
async def nameless(epmd_port: int) -> AsyncIterator[Node]:
    """A Pyrlang node without a name, on host 127.0.0.1."""
    node = Node(node_name=None, cookie=COOKIE, host="127.0.0.1")
    try:
        await asyncio.wait_for(node.wait_started(), TIMEOUT)
        yield node
    finally:
        node.destroy()


@pytest_asyncio.fixture
async def fake_nodes(epmd_port: int) -> AsyncIterator[list[FakeNode]]:
    """Two hand-driven nodes registered in EPMD."""
    nodes = [FakeNode(), FakeNode()]
    for node in nodes:
        await node.start(epmd_port)
    try:
        yield nodes
    finally:
        for node in nodes:
            node.stop()


def _send(node: Node, to: str, value: Any) -> "asyncio.Task[None]":
    """Start sending ``value`` to the process ``x`` on the node ``to``."""
    return asyncio.create_task(node.send(None, (Atom(to), Atom("x")), value))


async def _recv_name(peer: RawPeer) -> tuple[int, int, bytes]:
    """Flags, creation and Name field of the initiator's name message."""
    packet = await peer.recv()
    assert packet[:1] == b"N", packet
    peer_flags, creation, nlen = struct.unpack(">QIH", packet[1:15])
    assert len(packet) == 15 + nlen
    return peer_flags, creation, packet[15:]


def _named(name: str, creation: int = CREATION) -> bytes:
    """``'s', "named:", Nlen:16, Name, Creation:32``"""
    raw = name.encode("utf-8")
    return b"snamed:" + struct.pack(">H", len(raw)) + raw + struct.pack(">I", creation)


@pytest.mark.asyncio
async def test_named_by_erlang(erl_node: ErlNode, nameless: Node) -> None:
    # After distribution_SUITE:dyn_node_name_monitor: a node without a name
    # gets one from the first node it connects to.
    assert nameless.node_name_ == "nonode@nohost"
    with pytest.raises(NodeException, match="no name yet"):
        Process()
    await nameless.send(None, (Atom(erl_node.name), Atom("nobody")), Atom("hello"))
    name = nameless.node_name_
    assert name.endswith("@127.0.0.1") and name != "nonode@nohost"
    box = Mailbox()
    assert box.pid_.node_name_ == name
    nameless.register_name(box, Atom("box"))
    # Erlang knows the node under that name, hidden, and can talk to it.
    expr = (
        "[Py] = nodes(hidden), [] = nodes(), {box, Py} ! {self(), hello}, "
        "{Py, net_adm:ping(Py), "
        "receive R -> node(R) =:= Py after 10000 -> timeout end}."
    )
    erlang_side = asyncio.create_task(asyncio.to_thread(erl_node.eval, expr))
    sender, hello = await asyncio.wait_for(box.messages_.get(), TIMEOUT)
    assert hello == Atom("hello")
    await nameless.send(sender=box.pid_, receiver=sender, message=box.pid_)
    assert await erlang_side == "{'%s',pong,true}" % name, erl_node.log()


@pytest.mark.asyncio
async def test_name_message_and_adoption(
    nameless: Node, fake_nodes: list[FakeNode]
) -> None:
    """The nameless node sends its host with ``DFLAG_NAME_ME`` and creation
    0, unpublished; it takes the name and creation of ``named:`` and uses
    them towards the next node."""
    first, second = fake_nodes
    sending = _send(nameless, first.name, 5)
    peer = await first.accept()
    peer_flags, creation, host = await _recv_name(peer)
    assert peer_flags & flags.DFLAG_NAME_ME
    assert not peer_flags & flags.DFLAG_PUBLISHED
    assert (creation, host) == (0, b"127.0.0.1")
    peer.send(_named("given@127.0.0.1") + b"ignored")
    await peer.challenge_initiator(first.name)
    assert await peer.recv_reg_send() == ("x", 5)
    await asyncio.wait_for(sending, TIMEOUT)
    assert nameless.node_name_ == "given@127.0.0.1"
    pid = Process(passive=True).pid_
    assert (pid.node_name_, pid.creation_) == ("given@127.0.0.1", CREATION)

    sending = _send(nameless, second.name, 6)
    peer = await second.accept()
    peer_flags, creation, name = await _recv_name(peer)
    assert not peer_flags & (flags.DFLAG_NAME_ME | flags.DFLAG_PUBLISHED)
    assert (creation, name) == (CREATION, b"given@127.0.0.1")
    peer.send(b"sok")
    await peer.challenge_initiator(second.name)
    assert await peer.recv_reg_send() == ("x", 6)
    await asyncio.wait_for(sending, TIMEOUT)


@pytest.mark.asyncio
async def test_two_connections_at_once(
    nameless: Node, fake_nodes: list[FakeNode]
) -> None:
    """Only one node is asked for a name; the other connection waits for it."""
    first, second = fake_nodes
    sending = [_send(nameless, first.name, 7), _send(nameless, second.name, 8)]
    peer = await first.accept()
    peer_flags, _, _ = await _recv_name(peer)
    assert peer_flags & flags.DFLAG_NAME_ME
    await asyncio.sleep(0.3)
    assert second.connections_.empty()
    peer.send(_named("given@127.0.0.1"))
    await peer.challenge_initiator(first.name)
    other = await second.accept()
    peer_flags, creation, name = await _recv_name(other)
    assert not peer_flags & flags.DFLAG_NAME_ME
    assert (creation, name) == (CREATION, b"given@127.0.0.1")
    other.send(b"sok")
    await other.challenge_initiator(second.name)
    await asyncio.wait_for(asyncio.gather(*sending), TIMEOUT)


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "status",
    [
        pytest.param(b"sok", id="ok"),
        pytest.param(b"sok_simultaneous", id="ok_simultaneous"),
        pytest.param(b"snot_allowed", id="not_allowed"),
        pytest.param(b"salive", id="alive"),
        pytest.param(_named("given@other.host"), id="other-host"),
        pytest.param(_named("given"), id="no-host"),
        pytest.param(_named("@127.0.0.1"), id="no-name"),
        pytest.param(_named("given@127.0.0.1")[:-1], id="creation-cut"),
        pytest.param(_named("given@127.0.0.1")[:12], id="name-cut"),
        pytest.param(b"snamed:", id="nothing-after-named"),
        pytest.param(b"snamed:\x00\x02\xff\xfe\x00\x00\x00\x01", id="not-utf8"),
    ],
)
async def test_bad_answer_to_name_me(
    nameless: Node, fake_nodes: list[FakeNode], status: bytes
) -> None:
    """Anything but a proper ``named:`` fails the connection; the node
    stays nameless and can be named by the next node."""
    first, second = fake_nodes
    sending = _send(nameless, first.name, 9)
    peer = await first.accept()
    await _recv_name(peer)
    peer.send(status)
    with pytest.raises(DistributionError):
        await asyncio.wait_for(sending, TIMEOUT)
    assert await peer.closed_by_node()
    assert nameless.node_name_ == "nonode@nohost"

    sending = _send(nameless, second.name, 10)
    peer = await second.accept()
    peer_flags, _, _ = await _recv_name(peer)
    assert peer_flags & flags.DFLAG_NAME_ME
    peer.send(_named("later@127.0.0.1"))
    await peer.challenge_initiator(second.name)
    assert await peer.recv_reg_send() == ("x", 10)
    await asyncio.wait_for(sending, TIMEOUT)
    assert nameless.node_name_ == "later@127.0.0.1"


@pytest.mark.asyncio
async def test_name_is_not_taken_from_a_wrong_cookie(
    nameless: Node, fake_nodes: list[FakeNode]
) -> None:
    """The name counts only once the peer proved it knows the cookie."""
    first, _ = fake_nodes
    sending = _send(nameless, first.name, 11)
    peer = await first.accept()
    await _recv_name(peer)
    peer.send(_named("given@127.0.0.1"))
    # The acceptor's part with a digest made from another cookie.
    peer.send(
        b"N"
        + struct.pack(">QIIH", flags.DFLAGS_MANDATORY, 1, 1, len(first.name))
        + first.name.encode("latin-1")
    )
    reply = await peer.recv()
    assert reply[:1] == b"r"
    peer.send(b"a" + bytes(16))
    with pytest.raises(DistributionError):
        await asyncio.wait_for(sending, TIMEOUT)
    assert nameless.node_name_ == "nonode@nohost"
