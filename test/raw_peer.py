"""A hand-driven peer for handshake tests: plain sockets that speak just
enough of the distribution and EPMD protocols to play an Erlang node, for
input a real OTP node cannot be made to send.

Modelled on the helpers of ``erl_distribution_wb_SUITE`` (``send_name``,
``recv_status``, ``recv_challenge``, ``register_node``, ...). Nothing here
uses Pyrlang's own handshake code: packets are built with ``struct``.
"""

import asyncio
import struct
from hashlib import md5

from conftest import COOKIE, unique_name
from term import Atom, Pid, codec

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node

# Seconds to wait for a packet or for the node to close a connection.
WAIT = 10.0

# What erl_distribution_wb_SUITE:send_name/3 advertises.
PEER_FLAGS = flags.DFLAGS_MANDATORY | flags.DFLAG_MANDATORY_25_DIGEST


def digest(challenge: int, cookie: str = COOKIE) -> bytes:
    """``erlang:md5(Cookie ++ integer_to_list(Challenge))``"""
    return md5(cookie.encode("utf-8") + str(challenge).encode("ascii")).digest()


def name_packet(name: str, peer_flags: int = PEER_FLAGS, creation: int = 1) -> bytes:
    """``'N', Flags:64, Creation:32, Nlen:16, Name``"""
    raw = name.encode("latin-1")
    return b"N" + struct.pack(">QIH", peer_flags, creation, len(raw)) + raw


def challenge_packet(
    name: str, challenge: int, peer_flags: int = PEER_FLAGS, creation: int = 1
) -> bytes:
    """``'N', Flags:64, Challenge:32, Creation:32, Nlen:16, Name``"""
    raw = name.encode("latin-1")
    head = struct.pack(">QIIH", peer_flags, challenge, creation, len(raw))
    return b"N" + head + raw


# One TCP connection to or from the node under test.
class RawPeer:
    def __init__(
        self, reader: asyncio.StreamReader, writer: asyncio.StreamWriter
    ) -> None:
        self.reader_ = reader
        self.writer_ = writer
        self.node_flags_ = 0  # what the node advertised in its challenge

    @classmethod
    async def connect(cls, port: int) -> "RawPeer":
        reader, writer = await asyncio.open_connection("127.0.0.1", port)
        return cls(reader, writer)

    def send(self, packet: bytes, header: int = 2) -> None:
        """Send one packet with a ``header``-byte length prefix."""
        self.writer_.write(len(packet).to_bytes(header, "big") + packet)

    async def recv(self, header: int = 2) -> bytes:
        """The next packet, without its length prefix.

        :raises asyncio.IncompleteReadError: the node closed the connection
        """
        size = await asyncio.wait_for(self.reader_.readexactly(header), WAIT)
        return await asyncio.wait_for(
            self.reader_.readexactly(int.from_bytes(size, "big")), WAIT
        )

    async def recv_message(self) -> bytes:
        """The next packet of a connected peer that is not a tick."""
        while True:
            packet = await self.recv(4)
            if packet:
                return packet

    async def closed_by_node(self) -> bool:
        """True if the node closes the connection (what it sent before that
        is dropped)."""
        try:
            await asyncio.wait_for(self.reader_.read(), WAIT)
            return True
        except ConnectionError:
            return True
        except TimeoutError:
            return False

    def close(self) -> None:
        self.writer_.close()

    async def recv_challenge(self) -> tuple[int, int, int, str]:
        """Flags, challenge, creation and name of a challenge message."""
        packet = await self.recv()
        assert packet[:1] == b"N", packet
        peer_flags, challenge, creation, nlen = struct.unpack(">QIIH", packet[1:19])
        assert len(packet) == 19 + nlen, packet
        return peer_flags, challenge, creation, packet[19:].decode("latin-1")

    async def handshake_as_initiator(
        self,
        name: str,
        cookie: str = COOKIE,
        name_tail: bytes = b"",
        peer_flags: int = PEER_FLAGS,
    ) -> tuple[int, int, str]:
        """Play ``pending_up_md5`` up to the ack; the node's flags, creation
        and name. ``name_tail`` is appended after the Name field;
        ``peer_flags`` are the flags this peer advertises."""
        self.send(name_packet(name, peer_flags) + name_tail)
        assert await self.recv() == b"sok"
        return await self.answer_challenge(cookie)

    async def answer_challenge(self, cookie: str = COOKIE) -> tuple[int, int, str]:
        """The initiator's part after the status: challenge, reply, ack."""
        peer_flags, challenge, creation, node_name = await self.recv_challenge()
        self.node_flags_ = peer_flags
        my_challenge = 0x12345678
        self.send(b"r" + struct.pack(">I", my_challenge) + digest(challenge, cookie))
        assert await self.recv() == b"a" + digest(my_challenge, cookie)
        return peer_flags, creation, node_name

    async def recv_name(self) -> str:
        """The initiator's name from its name message."""
        packet = await self.recv()
        assert packet[:1] == b"N", packet
        _flags, _creation, nlen = struct.unpack(">QIH", packet[1:15])
        return packet[15 : 15 + nlen].decode("latin-1")

    async def handshake_as_acceptor(
        self, name: str, cookie: str = COOKIE, status: bytes = b"sok"
    ) -> str:
        """Play the accepting node up to the ack; the initiator's name."""
        initiator = await self.recv_name()
        self.send(status)
        await self.challenge_initiator(name, cookie)
        return initiator

    async def challenge_initiator(self, name: str, cookie: str = COOKIE) -> None:
        """The acceptor's part after the status: challenge, reply, ack."""
        my_challenge = 0x23456789
        self.send(challenge_packet(name, my_challenge))
        reply = await self.recv()
        assert reply[:1] == b"r" and len(reply) == 21, reply
        assert reply[5:] == digest(my_challenge, cookie)
        (challenge,) = struct.unpack(">I", reply[1:5])
        self.send(b"a" + digest(challenge, cookie))

    def send_message(self, sender_node: str, to_name: str, message: object) -> None:
        """REG_SEND ``message`` to the process registered as ``to_name``."""
        sender = Pid(node_name=Atom(sender_node), id=1, serial=0, creation=1)
        control = (6, sender, Atom(""), Atom(to_name))
        self.send(
            b"p" + codec.term_to_binary(control) + codec.term_to_binary(message), 4
        )

    def send_control(self, control: tuple, message: object = None) -> None:
        """A control message of a connected peer, with an optional payload."""
        packet = b"p" + codec.term_to_binary(control)
        if message is not None:
            packet += codec.term_to_binary(message)
        self.send(packet, 4)

    async def recv_control(self) -> tuple[tuple, object]:
        """The next control message and its payload (None if it has none)."""
        packet = await self.recv_message()
        assert packet[:1] == b"p", packet
        control, tail = codec.binary_to_term(packet[1:])
        assert isinstance(control, tuple), control
        return control, (codec.binary_to_term(tail)[0] if tail else None)

    async def recv_reg_send(self) -> tuple[str, object]:
        """The next message: the registered name it is for and the term."""
        packet = await self.recv_message()
        assert packet[:1] == b"p", packet
        control, tail = codec.binary_to_term(packet[1:])
        assert isinstance(control, tuple) and control[0] == 6, control
        return str(control[3]), codec.binary_to_term(tail)[0]


# A listening socket registered in EPMD under a node name, as
# erl_distribution_wb_SUITE:register_node does.
class FakeNode:
    def __init__(self, prefix: str = "raw") -> None:
        """:param prefix: start of the node name; decides who wins a
        simultaneous connect (the greater name)."""
        self.name = unique_name(prefix)
        self.connections_: asyncio.Queue[RawPeer] = asyncio.Queue()
        self.server_: asyncio.Server | None = None
        self.epmd_: asyncio.StreamWriter | None = None

    async def start(self, epmd_port: int, highest: int = 6, lowest: int = 6) -> None:
        """Listen and register with ALIVE2_REQ (the EPMD connection stays
        open, which keeps the registration)."""

        async def accepted(r: asyncio.StreamReader, w: asyncio.StreamWriter) -> None:
            self.connections_.put_nowait(RawPeer(r, w))

        self.server_ = await asyncio.start_server(accepted, "127.0.0.1", 0)
        port = self.server_.sockets[0].getsockname()[1]
        alive = self.name.split("@")[0].encode("latin-1")
        request = (
            struct.pack(">BHBBHHH", 120, port, 77, 0, highest, lowest, len(alive))
            + alive
            + struct.pack(">H", 0)
        )
        reader, self.epmd_ = await asyncio.open_connection("127.0.0.1", epmd_port)
        self.epmd_.write(struct.pack(">H", len(request)) + request)
        reply = await asyncio.wait_for(reader.readexactly(2), WAIT)
        assert reply[0] in (118, 121) and reply[1] == 0, reply

    async def accept(self) -> RawPeer:
        """The next connection made to this node."""
        return await asyncio.wait_for(self.connections_.get(), WAIT)

    def stop(self) -> None:
        if self.server_ is not None:
            self.server_.close()
        if self.epmd_ is not None:
            self.epmd_.close()
        while not self.connections_.empty():
            self.connections_.get_nowait().close()


async def dist_port(node: Node, epmd_port: int) -> int:
    """Where ``node`` listens, as the EPMD at ``epmd_port`` tells any peer."""
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    return found[1]


async def connect_peer(
    node: Node, epmd_port: int, peer_flags: int = PEER_FLAGS
) -> tuple[RawPeer, Pid]:
    """A hand-driven peer connected to ``node`` under a new node name
    (handshake done, advertising ``peer_flags``), and a pid on that peer."""
    peer = await RawPeer.connect(await dist_port(node, epmd_port))
    name = FakeNode().name
    await peer.handshake_as_initiator(name, peer_flags=peer_flags)
    return peer, Pid(Atom(name), 7, 0, 1)


# Flags of a peer that sends distribution headers and fragments.
HEADER_FLAGS = PEER_FLAGS | flags.DFLAG_DIST_HDR_ATOM_CACHE | flags.DFLAG_FRAGMENTS


def bare(term: object) -> bytes:
    """A term as it stands after a distribution header: no 131 byte."""
    return codec.term_to_binary(term)[1:]


def atom_refs(refs: list[tuple[int, str | None]], long_atoms: bool = False) -> bytes:
    """``NumberOfAtomCacheRefs, Flags, AtomCacheRefs`` of a distribution
    header. Each reference is ``(slot, text)``: the cache entry ``slot``
    (``SegmentIndex * 256 + InternalSegmentIndex``) is set to ``text``, or
    with ``None`` the entry set earlier is used."""
    if not refs:
        return b"\x00"
    nibbles = [(slot >> 8) | (0 if text is None else 8) for slot, text in refs]
    nibbles.append(1 if long_atoms else 0)
    if len(nibbles) % 2:
        nibbles.append(0)
    out = bytes([len(refs)]) + bytes(
        nibbles[i] | (nibbles[i + 1] << 4) for i in range(0, len(nibbles), 2)
    )
    for slot, text in refs:
        out += bytes([slot & 0xFF])
        if text is not None:
            raw = text.encode("utf-8")
            out += len(raw).to_bytes(2 if long_atoms else 1, "big") + raw
    return out


def dist_header(refs: list[tuple[int, str | None]] | None = None) -> bytes:
    """``131, 68`` and the atom cache references: a whole message follows."""
    return b"\x83\x44" + atom_refs(refs or [])


def frag_header(
    sequence: int, fragment: int, refs: list[tuple[int, str | None]] | None = None
) -> bytes:
    """``131, 69, SequenceId:64, FragmentId:64`` and the atom cache
    references: the first fragment of a message follows."""
    return b"\x83\x45" + struct.pack(">QQ", sequence, fragment) + atom_refs(refs or [])


def frag_cont(sequence: int, fragment: int) -> bytes:
    """``131, 70, SequenceId:64, FragmentId:64``: a further fragment follows."""
    return b"\x83\x46" + struct.pack(">QQ", sequence, fragment)
