"""Distribution headers, the atom cache and fragmented messages (plan step
PYRL-17).

Real Erlang nodes use all three towards Pyrlang once it advertises
``DFLAG_DIST_HDR_ATOM_CACHE`` and ``DFLAG_FRAGMENTS``, so every interop test
exercises them; the tests here aim at large messages and at the atom cache.
A hand-driven peer sends what cannot be arranged with a real node: the byte
example of the documentation and fragments interleaved in a chosen order.
"""

import asyncio
import struct
from typing import Any

import pytest
from conftest import TIMEOUT, Echo, ErlNode, Mailbox
from raw_peer import (
    HEADER_FLAGS,
    PEER_FLAGS,
    FakeNode,
    RawPeer,
    atom_refs,
    bare,
    dist_header,
    frag_cont,
    frag_header,
)
from term import Atom, Pid, codec

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node

pytestmark = pytest.mark.erlang


async def _connect(
    node: Node, epmd_port: int, peer_flags: int = HEADER_FLAGS
) -> tuple[RawPeer, str]:
    """A connected hand-driven peer and its node name."""
    name = FakeNode().name
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    await peer.handshake_as_initiator(name, peer_flags=peer_flags)
    return peer, name


async def _next(box: Mailbox) -> Any:
    return await asyncio.wait_for(box.messages_.get(), TIMEOUT)


# From erl_ext_dist, "Distribution Header for fragmented messages": the
# message {call, <0.245.2>, {set_get_state, <<0:1024>>}} to `reg` in two
# fragments of 128 payload bytes.
DOC_FIRST = bytes(
    [131, 69, 0, 0, 2, 168, 0, 0, 5, 83, 0, 0, 0, 0, 0, 0, 0, 2]
    + [5, 4, 137, 9, 10, 5, 236, 3, 114, 101, 103, 9, 4, 99, 97, 108, 108]
    + [238, 13, 115, 101, 116, 95, 103, 101, 116, 95, 115, 116, 97, 116, 101]
    + [104, 4, 97, 6, 103, 82, 0, 0, 0, 0, 85, 0, 0, 0, 0, 2, 82, 1, 82, 2]
    + [104, 3, 82, 3, 103, 82, 0, 0, 0, 0, 245, 0, 0, 0, 2, 2]
    + [104, 2, 82, 4, 109, 0, 0, 0, 128]
    + [0] * 103
)
DOC_SECOND = bytes(
    [131, 70, 0, 0, 2, 168, 0, 0, 5, 83, 0, 0, 0, 0, 0, 0, 0, 1] + [0] * 25
)


@pytest.mark.asyncio
async def test_documented_fragments(py_node: Node, epmd_port: int) -> None:
    """The byte example of the documentation arrives as its message."""
    box = Mailbox()
    py_node.register_name(box, Atom("reg"))
    peer, name = await _connect(py_node, epmd_port)
    try:
        # The example's first two atoms are "already cached" (the names of
        # the two nodes, entries 4:10 and 0:5): a message that caches them.
        peer.send(
            dist_header([(4 * 256 + 10, name), (5, py_node.node_name_)])
            + bare((6, Pid(Atom(name), 1, 0, 1), Atom(""), Atom("reg")))
            + bare(Atom("first")),
            4,
        )
        assert await _next(box) == Atom("first")
        peer.send(DOC_FIRST, 4)
        peer.send(DOC_SECOND, 4)
        assert await _next(box) == (
            Atom("call"),
            Pid(Atom(name), 245, 2, 2),
            (Atom("set_get_state"), bytes(128)),
        )
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_small_message_overtakes_fragments(py_node: Node, epmd_port: int) -> None:
    """A message between the fragments of others is delivered at once; two
    fragmented messages can be under way together."""
    box = Mailbox()
    py_node.register_name(box, Atom("box"))
    peer, name = await _connect(py_node, epmd_port)
    control = bare((6, Pid(Atom(name), 1, 0, 1), Atom(""), Atom("box")))
    big1 = bare((Atom("big"), 1, bytes(range(256)) * 40))
    big2 = bare((Atom("big"), 2, b"x" * 5000))
    try:
        peer.send(frag_header(7, 3) + control + big1[:100], 4)
        peer.send(dist_header() + control + bare(Atom("small1")), 4)
        assert await _next(box) == Atom("small1")
        peer.send(frag_header(8, 2) + control + big2[:1], 4)
        peer.send(frag_cont(7, 2) + big1[100:5000], 4)
        peer.send(dist_header() + control + bare(Atom("small2")), 4)
        assert await _next(box) == Atom("small2")
        peer.send(frag_cont(8, 1) + big2[1:], 4)
        assert await _next(box) == (Atom("big"), 2, b"x" * 5000)
        assert box.messages_.empty()
        peer.send(frag_cont(7, 1) + big1[5000:], 4)
        assert await _next(box) == (Atom("big"), 1, bytes(range(256)) * 40)
        # A sequence id is free again once its message is complete.
        peer.send(frag_header(7, 1) + control + bare(Atom("single")), 4)
        assert await _next(box) == Atom("single")
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_atom_cache_entries_are_replaced(py_node: Node, epmd_port: int) -> None:
    """An entry holds the atom last put there; long atoms use 2-byte
    lengths; 255 references fit in one header."""
    box = Mailbox()
    py_node.register_name(box, Atom("box"))
    peer, name = await _connect(py_node, epmd_port)
    sender = Pid(Atom(name), 1, 0, 1)
    control = bare((6, sender, Atom(""), Atom("box")))
    two_refs = b"\x68\x02\x52\x00\x52\x01"  # {ATOM_CACHE_REF 0, ATOM_CACHE_REF 1}
    try:
        peer.send(dist_header([(2047, "one"), (0, "two")]) + control + two_refs, 4)
        assert await _next(box) == (Atom("one"), Atom("two"))
        peer.send(dist_header([(0, None), (2047, None)]) + control + two_refs, 4)
        assert await _next(box) == (Atom("two"), Atom("one"))
        long_atom = "å" * 255  # 510 bytes of UTF-8
        peer.send(
            b"\x83\x44"
            + atom_refs([(2047, long_atom), (0, None)], long_atoms=True)
            + control
            + two_refs,
            4,
        )
        assert await _next(box) == (Atom(long_atom), Atom("two"))
        peer.send(dist_header([(2047, None)]) + control + b"\x52\x00", 4)
        assert await _next(box) == Atom(long_atom)
        many = [(i, "a%d" % i) for i in range(255)]
        peer.send(dist_header(many) + control + b"\x68\x02\x52\x00\x52\xfe", 4)
        assert await _next(box) == (Atom("a0"), Atom("a254"))
    finally:
        peer.close()


def _split(packet: bytes) -> tuple[int, int, int, bytes]:
    """Type, sequence id, fragment id and content of a packet with a
    distribution header that has no atom cache references."""
    assert packet[0] == 131, packet[:20]
    if packet[1] == 68:
        assert packet[2] == 0
        return 68, 0, 0, packet[3:]
    sequence, fragment = struct.unpack(">QQ", packet[2:18])
    if packet[1] == 69:
        assert packet[18] == 0
        return 69, sequence, fragment, packet[19:]
    assert packet[1] == 70, packet[:20]
    return 70, sequence, fragment, packet[18:]


@pytest.mark.asyncio
async def test_pyrlang_sends_headers_and_fragments(
    py_node: Node, epmd_port: int
) -> None:
    """Towards a peer with both flags Pyrlang sends ``131, 68, 0`` and terms
    without 131, and splits a large payload into fragments counting down."""
    peer, name = await _connect(py_node, epmd_port)
    remote = Pid(Atom(name), 1, 0, 1)
    big = (Atom("big"), b"0123456789" * 20000)  # 200 kB
    try:
        await py_node.send(sender=None, receiver=remote, message=Atom("small"))
        kind, _, _, content = _split(await peer.recv_message())
        assert kind == 68
        assert content == bare((2, Atom(""), remote)) + bare(Atom("small"))

        await py_node.send(sender=None, receiver=remote, message=big)
        kind, sequence, fragment, content = _split(await peer.recv_message())
        assert kind == 69 and fragment > 1
        control = bare((2, Atom(""), remote))
        assert content.startswith(control)
        payload = content[len(control) :]
        for expected in range(fragment - 1, 0, -1):
            kind, seq, frag, content = _split(await peer.recv_message())
            assert (kind, seq, frag) == (70, sequence, expected)
            payload += content
        assert payload == bare(big)

        # The next fragmented message has another sequence id.
        await py_node.send(sender=None, receiver=remote, message=big)
        kind, sequence2, _, _ = _split(await peer.recv_message())
        assert kind == 69 and sequence2 != sequence
    finally:
        peer.close()


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "peer_flags, first_bytes",
    [
        pytest.param(
            PEER_FLAGS | flags.DFLAG_DIST_HDR_ATOM_CACHE, b"\x83\x44\x00", id="header"
        ),
        pytest.param(PEER_FLAGS, b"p\x83", id="pass-through"),
    ],
)
async def test_no_fragments_without_the_flag(
    py_node: Node, epmd_port: int, peer_flags: int, first_bytes: bytes
) -> None:
    """A peer that did not advertise DFLAG_FRAGMENTS gets a large message
    in one packet, framed as its flags say."""
    peer, name = await _connect(py_node, epmd_port, peer_flags)
    remote = Pid(Atom(name), 1, 0, 1)
    big = b"0123456789" * 20000
    try:
        await py_node.send(sender=None, receiver=remote, message=big)
        packet = await peer.recv_message()
        assert packet.startswith(first_bytes)
        assert packet.endswith(codec.term_to_binary(big)[1:])
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_big_binary_with_small_messages(erl_node: ErlNode, py_node: Node) -> None:
    """A 10 MB binary from Erlang, echoed back, while another process
    exchanges small messages: all of them arrive unchanged. OTP sends the
    binary in 64 kB fragments, Pyrlang answers in fragments too."""
    Echo()
    # Connected first: OTP does not fragment what it sends while the
    # connection is being set up.
    node = py_node.node_name_
    expr = (
        "pong = net_adm:ping('%s'), "
        "py_fragments:big_and_small('%s', echo, 10 * 1024 * 1024, 200)." % (node, node)
    )
    result = await asyncio.to_thread(erl_node.eval, expr, 130.0)
    assert result == "{true,true}", erl_node.log()


@pytest.mark.asyncio
async def test_senders_killed_while_sending(erl_node: ErlNode, py_node: Node) -> None:
    # From distribution_SUITE:exit_dist_fragments
    """Processes killed while they send 1 MB messages leave the connection
    usable: it stays up, and a large message still makes the round trip."""
    Echo()
    node = py_node.node_name_
    expr = (
        "pong = net_adm:ping('%s'), "
        "true = erlang:monitor_node('%s', true), "
        "Reasons = py_fragments:exit_while_sending('%s', echo, 5, 8), "
        "Big = binary:copy(<<7>>, 3000000), "
        "Same = py_interop:echo('%s', echo, Big) =:= Big, "
        "Down = receive {nodedown, _} -> down after 0 -> up end, "
        "{lists:usort(Reasons), Same, Down}." % (node, node, node, node)
    )
    result = await asyncio.to_thread(erl_node.eval, expr, 130.0)
    assert result == "{[normal],true,up}", erl_node.log()


@pytest.mark.asyncio
@pytest.mark.parametrize("atoms", ["latin1", "unicode"])
async def test_contended_atom_cache_entry(
    erl_node: ErlNode, py_node: Node, atoms: str
) -> None:
    # From distribution_SUITE:contended_atom_cache_entry and
    # contended_unicode_atom_cache_entry
    """Ten processes send atoms that all use one atom cache entry; every
    message comes back with its own atom."""
    Echo()
    expr = "lists:usort(py_fragments:contended('%s', echo, %s, 10, 1000))." % (
        py_node.node_name_,
        atoms,
    )
    result = await asyncio.to_thread(erl_node.eval, expr, 130.0)
    assert result == "[ok]", erl_node.log()
