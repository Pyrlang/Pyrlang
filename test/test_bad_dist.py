"""Malformed traffic from a connected peer (plan step PYRL-09).

A hand-driven peer completes the handshake and then sends what a real node
will not. After every bad packet the node has closed that connection, a
second connection that was open all along still works, and a new one can be
made. Based on ``distribution_SUITE:bad_dist_structure``,
``bad_dist_ext_control`` and ``bad_dist_ext_size``.
"""

import asyncio
from typing import Any

import pytest
from conftest import TIMEOUT, Mailbox, started_node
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
from term import Atom, Pid, Reference, codec
from term.list import ImproperList

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node

pytestmark = pytest.mark.erlang

# Stand-ins the cases below are written with; replaced by real values.
PID = Pid(Atom("remote@127.0.0.1"), 7, 0, 1)  # a process on the bad peer
LOCAL = Pid(Atom("local@127.0.0.1"), 0, 0, 1)  # the Python process `box`
REF = Reference(Atom("remote@127.0.0.1"), 1, b"\x00\x00\x00\x01")


def _t(term: Any) -> bytes:
    return codec.term_to_binary(term)


# name -> (control term, payload term or None); every one must close.
BAD_CONTROL: dict[str, tuple[Any, Any]] = {
    # Not a control tuple at all
    "atom": (Atom("link"), None),
    "list": ([1, PID, LOCAL], None),
    "integer": (1, None),
    "empty_tuple": ((), None),
    "number_is_atom": ((Atom("link"), PID, LOCAL), None),
    "number_is_pid": ((PID, PID, LOCAL), None),
    "unknown_number": ((99, PID, LOCAL), None),
    "negative_number": ((-1, PID, LOCAL), None),
    # From distribution_SUITE:bad_dist_structure: wrong arity
    "link_arity_1": ((1,), None),
    "link_arity_4": ((1, PID, LOCAL, PID), None),
    "send_arity_2": ((2, Atom("")), 1),
    "exit_arity_3": ((3, PID, LOCAL), None),
    "exit_arity_5": ((3, PID, LOCAL, Atom("normal"), Atom("normal")), None),
    "reg_send_arity_3": ((6, PID, Atom("")), 1),
    "exit2_arity_3": ((8, PID, LOCAL), None),
    "monitor_p_arity_3": ((19, PID, LOCAL), None),
    "demonitor_p_arity_3": ((20, PID, LOCAL), None),
    "monitor_p_exit_arity_4": ((21, LOCAL, PID, Atom("normal")), None),
    "monitor_p_exit_arity_6": (
        (21, LOCAL, PID, REF, Atom("normal"), Atom("normal")),
        None,
    ),
    "unlink_id_arity_3": ((35, 1, PID), None),
    "unlink_id_ack_arity_3": ((36, 1, PID), None),
    # From distribution_SUITE:bad_dist_structure: wrong element types
    "link_from_ref": ((1, REF, LOCAL), None),
    "link_to_atom": ((1, PID, Atom("normal")), None),
    "send_to_atom": ((2, Atom(""), Atom("box")), 1),
    "exit_from_ref": ((3, REF, Atom("normal"), Atom("normal")), None),
    "exit_to_atom": ((3, PID, Atom("normal"), Atom("normal")), None),
    "reg_send_from_atom": ((6, Atom("x"), Atom(""), Atom("box")), 1),
    "reg_send_to_pid": ((6, PID, Atom(""), LOCAL), 1),
    "exit2_from_ref": ((8, REF, Atom("normal"), Atom("normal")), None),
    "monitor_p_ref_is_atom": ((19, PID, LOCAL, Atom("normal")), None),
    "monitor_p_from_atom": ((19, Atom("x"), LOCAL, REF), None),
    "demonitor_p_ref_is_atom": ((20, PID, LOCAL, Atom("normal")), None),
    "monitor_p_exit_ref_is_pid": ((21, LOCAL, PID, PID, Atom("normal")), None),
    "unlink_id_zero": ((35, 0, PID, LOCAL), None),
    "unlink_id_too_big": ((35, 1 << 64, PID, LOCAL), None),
    "unlink_id_atom": ((35, Atom("one"), PID, LOCAL), None),
    "unlink_id_from_atom": ((35, 1, Atom("x"), LOCAL), None),
    "unlink_id_ack_bool": ((36, True, PID, LOCAL), None),
    # SPAWN_REQUEST, as dist.c checks it
    "spawn_arity_5": ((29, REF, PID, PID, (Atom("m"), Atom("f"), 0)), []),
    "spawn_req_id_is_pid": ((29, PID, PID, PID, (Atom("m"), Atom("f"), 0), []), []),
    "spawn_from_atom": (
        (29, REF, Atom("x"), PID, (Atom("m"), Atom("f"), 0), []),
        [],
    ),
    "spawn_group_leader_atom": (
        (29, REF, PID, Atom("x"), (Atom("m"), Atom("f"), 0), []),
        [],
    ),
    "spawn_mfa_arity_2": ((29, REF, PID, PID, (Atom("m"), Atom("f")), []), []),
    "spawn_mfa_module_is_binary": ((29, REF, PID, PID, (b"m", Atom("f"), 0), []), []),
    "spawn_mfa_arity_is_atom": (
        (29, REF, PID, PID, (Atom("m"), Atom("f"), Atom("a")), []),
        [],
    ),
    "spawn_options_not_a_list": (
        (29, REF, PID, PID, (Atom("m"), Atom("f"), 0), Atom("link")),
        [],
    ),
    "spawn_options_improper": (
        (29, REF, PID, PID, (Atom("m"), Atom("f"), 0), ImproperList([Atom("link")], 1)),
        [],
    ),
    "spawn_without_arguments": (
        (29, REF, PID, PID, (Atom("m"), Atom("f"), 0), []),
        None,
    ),
    "spawn_tt_arity_6": ((30, REF, PID, PID, (Atom("m"), Atom("f"), 0), []), []),
    # ALTACT_SIG_SEND (OTP 28), as dist.c checks it
    "altact_arity_3": ((37, 0, PID), 1),
    "altact_flags_negative": ((37, -1, PID, LOCAL), 1),
    "altact_flags_atom": ((37, Atom("prio"), PID, LOCAL), 1),
    "altact_from_atom": ((37, 0, Atom("x"), LOCAL), 1),
    "altact_token_missing": ((37, 2, PID, LOCAL), 1),
    "altact_alias_and_name": ((37, 4 | 8, PID, REF), 1),
    "altact_alias_is_pid": ((37, 4, PID, LOCAL), 1),
    "altact_name_is_pid": ((37, 8, PID, LOCAL), 1),
    "altact_pid_is_ref": ((37, 0, PID, REF), 1),
    "altact_pid_is_atom": ((37, 16, PID, Atom("box")), Atom("reason")),
    "altact_without_data": ((37, 0, PID, LOCAL), None),
    # A message where there cannot be one, none where there must be one
    "link_with_message": ((1, PID, LOCAL), Atom("extra")),
    "exit_with_message": ((3, PID, LOCAL, Atom("normal")), Atom("extra")),
    "send_without_message": ((2, Atom(""), LOCAL), None),
    "reg_send_without_message": ((6, PID, Atom(""), Atom("box")), None),
}

_GOOD = b"p" + _t((6, PID, Atom(""), Atom("box")))

# name -> the whole packet; every one must close.
BAD_PACKETS: dict[str, bytes] = {
    # Unknown packet types (131 68 is a distribution header, which this
    # peer did not negotiate: it advertised neither flag)
    "type_x": b"x" + _GOOD[1:],
    "type_dist_header": b"\x83\x44\x00" + _GOOD[1:],
    "type_nul": b"\x00",
    # Undecodable bytes
    "control_no_version": b"p" + _t((1, PID, LOCAL))[1:],
    "control_unknown_tag": b"p\x83\xff\x00",
    "control_only_version": b"p\x83",
    "control_cut": (b"p" + _t((1, PID, LOCAL)))[:-3],
    "p_only": b"p",
    # From distribution_SUITE:bad_dist_ext_size / bad_dist_ext_control:
    # the message is cut, garbage, or followed by more
    "message_cut": (_GOOD + _t((Atom("hello"), b"0123456789")))[:-4],
    "message_only_version": _GOOD + b"\x83",
    "message_no_version": _GOOD + _t(Atom("hello"))[1:],
    "message_unknown_tag": _GOOD + b"\x83\xff",
    "message_huge_tuple": _GOOD + b"\x83\x69\xff\xff\xff\xff",
    "message_then_more": _GOOD + _t(1) + _t(2),
    "message_then_byte": _GOOD + _t(1) + b"\x00",
}


def _real(term: Any, remote: Pid, local: Pid) -> Any:
    """Replace the stand-in pids of a case by the real ones."""
    if term is PID:
        return remote
    if term is LOCAL:
        return local
    if isinstance(term, tuple):
        return tuple(_real(t, remote, local) for t in term)
    return term


# A node with a well-behaved peer connected, a registered mailbox, and the
# means to connect an offender.
class Scene:
    def __init__(self, node: Node, epmd_port: int) -> None:
        self.node = node
        self.epmd_port = epmd_port
        self.box = Mailbox()
        node.register_name(self.box, Atom("box"))
        self.peers: list[RawPeer] = []
        self.bystander_name = FakeNode().name

    async def connect(self, name: str, peer_flags: int = PEER_FLAGS) -> RawPeer:
        found = await EPMDClient.query_node(self.node.node_name_, self.epmd_port)
        assert found is not None
        peer = await RawPeer.connect(found[1])
        self.peers.append(peer)
        await peer.handshake_as_initiator(name, peer_flags=peer_flags)
        return peer

    async def works(self, peer: RawPeer, name: str, token: int) -> None:
        """A message sent over ``peer`` arrives."""
        peer.send_message(name, "box", token)
        assert await asyncio.wait_for(self.box.messages_.get(), TIMEOUT) == token

    async def after_bad_packet(self, offender: RawPeer, bystander: RawPeer) -> None:
        assert await offender.closed_by_node()
        assert self.box.messages_.empty()
        await self.works(bystander, self.bystander_name, 1)
        again_name = FakeNode().name
        await self.works(await self.connect(again_name), again_name, 2)

    def close(self) -> None:
        for peer in self.peers:
            peer.close()


@pytest.fixture
def scene(py_node: Node, epmd_port: int) -> Any:
    s = Scene(py_node, epmd_port)
    try:
        yield s
    finally:
        s.close()


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(BAD_CONTROL))
async def test_bad_control_message(scene: Scene, case: str) -> None:
    bystander = await scene.connect(scene.bystander_name)
    name = FakeNode().name
    offender = await scene.connect(name)
    remote = Pid(Atom(name), 7, 0, 1)
    control, message = BAD_CONTROL[case]
    offender.send_control(_real(control, remote, scene.box.pid_), message)
    await scene.after_bad_packet(offender, bystander)
    assert scene.node.where_is_process(scene.box.pid_) is scene.box
    assert scene.box.links() == set()


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(BAD_PACKETS))
async def test_bad_packet(scene: Scene, case: str) -> None:
    bystander = await scene.connect(scene.bystander_name)
    offender = await scene.connect(FakeNode().name)
    offender.send(BAD_PACKETS[case], 4)
    await scene.after_bad_packet(offender, bystander)


# What follows a distribution header: a control message and a message,
# each without the 131 byte.
_CONTROL = bare((6, PID, Atom(""), Atom("box")))
_HELLO = bare(Atom("hello"))

# name -> the packets of a peer that negotiated distribution headers and
# fragments; the node must close the connection.
BAD_HEADER_PACKETS: dict[str, list[bytes]] = {
    # Not a distribution header
    "pass_through_packet": [_GOOD + _t(1)],
    "no_version_magic": [b"\x44\x00" + _CONTROL + _HELLO],
    "unknown_header_type": [b"\x83\x47" + _CONTROL + _HELLO],
    "only_version_magic": [b"\x83"],
    # A header that ends early or holds a bad atom
    "header_without_count": [b"\x83\x44"],
    "flags_cut": [b"\x83\x44\x03\x88"],
    "references_cut": [b"\x83\x44\x01\x08"],
    "atom_length_cut": [b"\x83\x44\x01\x08\x00"],
    "atom_text_cut": [b"\x83\x44\x01\x08\x00\x05ab"],
    "atom_not_utf8": [b"\x83\x44\x01\x08\x00\x02\xff\xfe" + _CONTROL + _HELLO],
    "atom_of_256_characters": [
        b"\x83\x44" + atom_refs([(0, "a" * 256)], long_atoms=True) + _CONTROL + _HELLO
    ],
    "entry_never_set": [dist_header([(77, None)]) + _CONTROL + _HELLO],
    # Terms that do not fit their header
    "reference_beyond_header": [dist_header([(0, "a")]) + _CONTROL + b"\x52\x01"],
    "reference_without_any": [dist_header() + _CONTROL + b"\x52\x00"],
    "terms_with_version_byte": [
        dist_header() + _t((6, PID, Atom(""), Atom("box"))) + _t(1)
    ],
    "control_cut": [dist_header() + _CONTROL[:-3]],
    "message_then_more": [dist_header() + _CONTROL + _HELLO + _HELLO],
    # From distribution_SUITE:bad_dist_fragments
    "fragment_not_started": [frag_cont(9, 1) + _HELLO],
    "fragment_skipped": [
        frag_header(9, 3) + _CONTROL + _HELLO[:2],
        frag_cont(9, 1) + _HELLO[2:],
    ],
    "sequence_started_twice": [
        frag_header(9, 3) + _CONTROL + _HELLO[:2],
        frag_header(9, 3) + _CONTROL + _HELLO[:2],
    ],
    "fragment_broken_control": [
        frag_header(9, 1) + bare((2, Atom(""), LOCAL, Atom("broken"))) + _HELLO
    ],
    "fragment_exit_bad_payload": [frag_header(9, 1) + bare((24, PID, LOCAL)) + b"\x83"],
    "fragment_exit2_bad_payload": [
        frag_header(9, 1) + bare((26, PID, LOCAL)) + b"\x84"
    ],
    "fragment_down_bad_payload": [
        frag_header(9, 1) + bare((28, PID, LOCAL, REF)) + b"\x85"
    ],
    # Fragment ids count down to 1
    "fragment_id_zero": [frag_header(9, 0) + _CONTROL + _HELLO],
    "continuation_id_zero": [frag_header(9, 2) + _CONTROL, frag_cont(9, 0) + _HELLO],
    "fragment_id_repeated": [frag_header(9, 2) + _CONTROL, frag_cont(9, 2) + _HELLO],
    "fragment_header_cut": [b"\x83\x45\x00\x00"],
    "continuation_header_cut": [b"\x83\x46" + bytes(15)],
    "last_fragment_without_rest": [
        frag_header(9, 2) + _CONTROL + _HELLO[:2],
        frag_cont(9, 1),
    ],
}


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(BAD_HEADER_PACKETS))
async def test_bad_header_packet(scene: Scene, case: str) -> None:
    bystander = await scene.connect(scene.bystander_name)
    offender = await scene.connect(FakeNode().name, HEADER_FLAGS)
    for packet in BAD_HEADER_PACKETS[case]:
        offender.send(packet, 4)
    await scene.after_bad_packet(offender, bystander)


@pytest.mark.asyncio
async def test_fragment_without_the_flag(scene: Scene) -> None:
    """A fragment from a peer that did not advertise DFLAG_FRAGMENTS."""
    bystander = await scene.connect(scene.bystander_name)
    header_only = PEER_FLAGS | flags.DFLAG_DIST_HDR_ATOM_CACHE
    offender = await scene.connect(FakeNode().name, header_only)
    # A plain header is what this peer may send.
    offender.send(dist_header() + _CONTROL + bare(5), 4)
    assert await asyncio.wait_for(scene.box.messages_.get(), TIMEOUT) == 5
    offender.send(frag_header(9, 1) + _CONTROL + _HELLO, 4)
    await scene.after_bad_packet(offender, bystander)


@pytest.mark.asyncio
async def test_peer_closes_inside_a_fragmented_message(scene: Scene) -> None:
    # From distribution_SUITE:bad_dist_fragments ({hdr, 3, ...}, close)
    bystander = await scene.connect(scene.bystander_name)
    name = FakeNode().name
    offender = await scene.connect(name, HEADER_FLAGS)
    offender.send(frag_header(9, 3) + _CONTROL + _HELLO[:2], 4)
    offender.close()
    await scene.works(bystander, scene.bystander_name, 1)
    assert scene.box.messages_.empty()
    # The same node name connects again and may reuse the sequence id.
    again = await scene.connect(name, HEADER_FLAGS)
    again.send(frag_header(9, 2) + _CONTROL + _HELLO[:2], 4)
    again.send(frag_cont(9, 1) + _HELLO[2:], 4)
    assert await asyncio.wait_for(scene.box.messages_.get(), TIMEOUT) == Atom("hello")


@pytest.mark.asyncio
@pytest.mark.parametrize("flood", ["one_large_message", "many_started_messages"])
async def test_unfinished_fragments_are_limited(epmd_port: int, flood: str) -> None:
    """A peer whose unfinished fragmented messages exceed
    ``Node(max_fragmented_size=...)`` is disconnected; others are not."""
    async with started_node(epmd_port, max_fragmented_size=20000) as node:
        s = Scene(node, epmd_port)
        try:
            bystander = await s.connect(s.bystander_name, HEADER_FLAGS)
            # Within the limit: a 15 kB message in two fragments arrives.
            ok = bare(b"x" * 15000)
            bystander.send(frag_header(1, 2) + _CONTROL + ok[:8000], 4)
            bystander.send(frag_cont(1, 1) + ok[8000:], 4)
            assert (
                await asyncio.wait_for(s.box.messages_.get(), TIMEOUT) == b"x" * 15000
            )
            offender = await s.connect(FakeNode().name, HEADER_FLAGS)
            if flood == "one_large_message":
                offender.send(frag_header(1, 1000) + _CONTROL + bytes(8000), 4)
                for fragment in (999, 998):
                    offender.send(frag_cont(1, fragment) + bytes(8000), 4)
            else:
                for sequence in range(200):
                    offender.send(frag_header(sequence, 2) + _CONTROL, 4)
            assert await offender.closed_by_node()
            assert s.box.messages_.empty()
            bystander.send(dist_header() + _CONTROL + bare(1), 4)
            assert await asyncio.wait_for(s.box.messages_.get(), TIMEOUT) == 1
        finally:
            s.close()


# Valid control messages this node does not act on: dropped, connection kept.
TOLERATED: dict[str, tuple[Any, Any]] = {
    "group_leader": ((7, PID, LOCAL), None),
    "spawn_reply": ((31, REF, LOCAL, 0, PID), None),
    "alias_send": ((33, PID, REF), Atom("to_an_alias")),
    "obsolete_unlink": ((4, PID, LOCAL), None),
    "exit_for_no_link": ((3, PID, LOCAL, Atom("boom")), None),
    "unlink_id_for_no_link": ((35, 9, PID, LOCAL), None),
    "ack_for_no_unlink": ((36, 9, PID, LOCAL), None),
    "demonitor_unknown_ref": ((20, PID, LOCAL, REF), None),
}


@pytest.mark.asyncio
@pytest.mark.parametrize("case", sorted(TOLERATED))
async def test_tolerated_control_message(scene: Scene, case: str) -> None:
    name = FakeNode().name
    peer = await scene.connect(name)
    remote = Pid(Atom(name), 7, 0, 1)
    control, message = TOLERATED[case]
    peer.send_control(_real(control, remote, scene.box.pid_), message)
    # Still connected, and the mailbox process is alive and got nothing else.
    await scene.works(peer, name, 3)
    assert scene.box.messages_.empty()
    assert scene.node.where_is_process(scene.box.pid_) is scene.box


@pytest.mark.asyncio
async def test_signals_to_missing_processes(scene: Scene) -> None:
    """Well-formed signals for processes that do not exist are not errors."""
    name = FakeNode().name
    peer = await scene.connect(name)
    remote = Pid(Atom(name), 7, 0, 1)
    ghost = Pid(Atom(scene.node.node_name_), 999999, 0, scene.node.dist_.creation_)
    peer.send_control((2, Atom(""), ghost), Atom("lost"))
    peer.send_control((6, remote, Atom(""), Atom("nobody_home")), Atom("lost"))
    peer.send_control((3, remote, ghost, Atom("boom")))
    peer.send_control((8, remote, ghost, Atom("boom")))
    peer.send_control((35, 3, remote, ghost))
    ack, _ = await peer.recv_control()
    assert ack == (36, 3, ghost, remote)
    await scene.works(peer, name, 4)
