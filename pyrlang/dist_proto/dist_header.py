# Copyright 2026, the Pyrlang authors
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
# http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

"""Framing of the packets of an established connection, over ``bytes``:
pass-through packets, the distribution header with its atom cache, and
fragmented messages ("Distribution Header" in ``erl_ext_dist``; the checks
follow ``erts_prepare_dist_ext`` in OTP 29's ``external.c``). A peer's bytes
are untrusted: everything wrong raises
:py:class:`~pyrlang.errors.DistributionError`, and the caller closes that
connection.
"""

import struct
from dataclasses import dataclass
from typing import Optional

from pyrlang.errors import DistributionError

# First byte of a packet from a peer that negotiated neither
# DFLAG_DIST_HDR_ATOM_CACHE nor DFLAG_FRAGMENTS; its terms carry 131 each.
PASS_THROUGH = 112

# First byte of every other packet; the terms after its header carry no 131.
VERSION_MAGIC = 131

# Second byte: a whole message, the first fragment of one (OTP 22), a
# further fragment.
DIST_HEADER = 68
DIST_FRAG_HEADER = 69
DIST_FRAG_CONT = 70

# Entries of an atom cache: 8 segments of 256 (ERTS_ATOM_CACHE_SIZE).
ATOM_CACHE_SIZE = 2048

# Most characters in an atom (MAX_ATOM_CHARACTERS).
_MAX_ATOM_CHARS = 255

# Payload bytes per fragment that this node sends (ERTS_DIST_FRAGMENT_SIZE).
FRAGMENT_SIZE = 64 * 1024

# Default limit on the bytes of unfinished fragmented messages held for one
# connection.
DEFAULT_MAX_FRAGMENTED_SIZE = 256 * 1024 * 1024

# Bytes an unfinished sequence counts for besides its data, so that many
# empty sequences are limited too.
_SEQUENCE_OVERHEAD = 256

# SequenceId:64, FragmentId:64 after the two tag bytes of a fragment.
_FRAGMENT_IDS = struct.Struct(">QQ")


@dataclass(frozen=True)
class Message:
    """One complete control message with its payload, as it arrived."""

    data: bytes  # the control message, then the payload if there is one
    # What ATOM_CACHE_REF indexes in the terms of ``data``, which then have
    # no 131 byte each; None for a pass-through packet (131 before each term).
    atoms: Optional[tuple[str, ...]]


# A fragmented message that is not complete yet.
class _Sequence:
    __slots__ = ("atoms", "chunks", "next_id", "size")

    def __init__(self, atoms: tuple[str, ...], first: bytes, next_id: int) -> None:
        self.atoms = atoms
        self.chunks = [first]
        self.next_id = next_id  # the FragmentId the next fragment must have
        self.size = len(first) + _SEQUENCE_OVERHEAD


class Incoming:
    """The receiving side of one connection: the atom cache the peer fills
    and the fragmented messages it has started.
    """

    def __init__(
        self,
        headers: bool,
        fragments: bool,
        max_fragmented_size: int = DEFAULT_MAX_FRAGMENTED_SIZE,
    ) -> None:
        """:param headers: DFLAG_DIST_HDR_ATOM_CACHE or DFLAG_FRAGMENTS was
            negotiated: packets start with a distribution header; without,
            they are pass-through packets
        :param fragments: DFLAG_FRAGMENTS was negotiated
        :param max_fragmented_size: most bytes of unfinished fragmented
            messages to hold
        """
        self.headers_ = headers
        self.fragments_ = fragments
        self.max_fragmented_size_ = max_fragmented_size
        self.cache_: list[Optional[str]] = [None] * ATOM_CACHE_SIZE
        self.sequences_: dict[int, _Sequence] = {}
        self.held_ = 0  # bytes counted for the unfinished sequences

    def clear(self) -> None:
        """Drop unfinished messages (the connection is gone)."""
        self.sequences_.clear()
        self.held_ = 0

    def packet(self, data: bytes) -> Optional[Message]:
        """Take one packet (without its length, not a tick).

        :return: the message it completes, or None for a fragment of a
            message that is not complete yet
        :raises DistributionError: malformed, or not what was negotiated
        """
        if not self.headers_:
            if data[0] != PASS_THROUGH:
                raise DistributionError(
                    "Packet type %r is not supported (only pass-through 'p' "
                    "was negotiated)" % data[:1]
                )
            return Message(data[1:], None)
        if len(data) < 2 or data[0] != VERSION_MAGIC:
            raise DistributionError(
                "Packet starting with %r where a distribution header is "
                "expected" % data[:2]
            )
        kind = data[1]
        if kind == DIST_HEADER:
            atoms, pos = self._atom_refs(data, 2)
            return Message(data[pos:], atoms)
        if kind in (DIST_FRAG_HEADER, DIST_FRAG_CONT):
            if not self.fragments_:
                raise DistributionError("A fragment, but fragments were not negotiated")
            if len(data) < 2 + _FRAGMENT_IDS.size:
                raise DistributionError("Fragment header cut short")
            sequence_id, fragment_id = _FRAGMENT_IDS.unpack_from(data, 2)
            if fragment_id == 0:
                raise DistributionError("Fragment id 0")
            pos = 2 + _FRAGMENT_IDS.size
            if kind == DIST_FRAG_HEADER:
                atoms, pos = self._atom_refs(data, pos)
                return self._first_fragment(sequence_id, fragment_id, atoms, data[pos:])
            return self._next_fragment(sequence_id, fragment_id, data[pos:])
        raise DistributionError("Unknown distribution header type %d" % kind)

    def _first_fragment(
        self, sequence_id: int, fragment_id: int, atoms: tuple[str, ...], body: bytes
    ) -> Optional[Message]:
        if sequence_id in self.sequences_:
            raise DistributionError(
                "Fragmented message %d started again before it ended" % sequence_id
            )
        if fragment_id == 1:
            return Message(body, atoms)
        sequence = _Sequence(atoms, body, fragment_id - 1)
        self._hold(sequence.size)
        self.sequences_[sequence_id] = sequence
        return None

    def _next_fragment(
        self, sequence_id: int, fragment_id: int, body: bytes
    ) -> Optional[Message]:
        sequence = self.sequences_.get(sequence_id)
        if sequence is None:
            raise DistributionError(
                "Fragment %d of message %d, which was not started"
                % (fragment_id, sequence_id)
            )
        if fragment_id != sequence.next_id:
            raise DistributionError(
                "Fragment %d of message %d where fragment %d is expected"
                % (fragment_id, sequence_id, sequence.next_id)
            )
        if fragment_id > 1:
            self._hold(len(body))
            sequence.size += len(body)
            sequence.chunks.append(body)
            sequence.next_id -= 1
            return None
        del self.sequences_[sequence_id]
        self.held_ -= sequence.size
        sequence.chunks.append(body)
        return Message(b"".join(sequence.chunks), sequence.atoms)

    def _hold(self, size: int) -> None:
        """Count ``size`` more bytes of unfinished messages."""
        self.held_ += size
        if self.held_ > self.max_fragmented_size_:
            raise DistributionError(
                "Unfinished fragmented messages exceed %d bytes"
                % self.max_fragmented_size_
            )

    def _atom_refs(self, data: bytes, pos: int) -> tuple[tuple[str, ...], int]:
        """Read ``NumberOfAtomCacheRefs, Flags, AtomCacheRefs`` at ``pos``:
        new entries go into the cache.

        :return: the atom of every reference index, and where the terms start
        """
        end = len(data)
        if pos >= end:
            raise DistributionError("Distribution header cut short")
        count = data[pos]
        pos += 1
        if count == 0:
            return (), pos
        # Half a byte of flags per reference and one more for LongAtoms.
        flags_at = pos
        pos += count // 2 + 1
        if pos > end:
            raise DistributionError("Distribution header: flags cut short")

        def flags(index: int) -> int:
            return (data[flags_at + index // 2] >> (4 * (index % 2))) & 0xF

        long_atoms = flags(count) & 1
        atoms = []
        for index in range(count):
            if pos >= end:
                raise DistributionError("Distribution header: references cut short")
            entry_flags = flags(index)
            slot = ((entry_flags & 7) << 8) + data[pos]
            pos += 1
            if not entry_flags & 8:
                cached = self.cache_[slot]
                if cached is None:
                    raise DistributionError(
                        "Distribution header refers to atom cache entry %d, "
                        "which was never set" % slot
                    )
                atoms.append(cached)
                continue
            size_bytes = 2 if long_atoms else 1
            if pos + size_bytes > end:
                raise DistributionError("Distribution header: atom length cut short")
            size = int.from_bytes(data[pos : pos + size_bytes], "big")
            pos += size_bytes
            if pos + size > end:
                raise DistributionError("Distribution header: atom text cut short")
            try:
                text = data[pos : pos + size].decode("utf-8")
            except UnicodeDecodeError as e:
                raise DistributionError(
                    "Distribution header: atom is not valid UTF-8"
                ) from e
            if len(text) > _MAX_ATOM_CHARS:
                raise DistributionError(
                    "Distribution header: atom of %d characters" % len(text)
                )
            pos += size
            self.cache_[slot] = text
            atoms.append(text)
        return tuple(atoms), pos


def encode_packets(
    control: bytes,
    payload: Optional[bytes],
    headers: bool,
    fragments: bool,
    sequence_id: int,
    fragment_size: int = FRAGMENT_SIZE,
) -> list[bytes]:
    """The packets (without their length) that carry one control message.

    :param control: the encoded control message, without the 131 byte
    :param payload: the encoded message or exit reason, without the 131
        byte; None if the control message has none
    :param headers: as for :py:class:`Incoming`; this node sends headers
        without atom cache references
    :param fragments: a payload of more than ``fragment_size`` bytes is
        split (DFLAG_FRAGMENTS was negotiated)
    :param sequence_id: identifies the message among those being sent, if
        it is fragmented
    """
    if not headers:
        packet = bytes((PASS_THROUGH, VERSION_MAGIC)) + control
        if payload is not None:
            packet += bytes((VERSION_MAGIC,)) + payload
        return [packet]
    if payload is None:
        return [bytes((VERSION_MAGIC, DIST_HEADER, 0)) + control]
    if not fragments or len(payload) <= fragment_size:
        return [bytes((VERSION_MAGIC, DIST_HEADER, 0)) + control + payload]
    # Only the payload may be split; the ids count down to 1.
    count = -(-len(payload) // fragment_size)
    packets = [
        bytes((VERSION_MAGIC, DIST_FRAG_HEADER))
        + _FRAGMENT_IDS.pack(sequence_id, count)
        + b"\x00"
        + control
        + payload[:fragment_size]
    ]
    for n in range(1, count):
        packets.append(
            bytes((VERSION_MAGIC, DIST_FRAG_CONT))
            + _FRAGMENT_IDS.pack(sequence_id, count - n)
            + payload[n * fragment_size : (n + 1) * fragment_size]
        )
    return packets


__all__ = ["Incoming", "Message", "encode_packets"]
