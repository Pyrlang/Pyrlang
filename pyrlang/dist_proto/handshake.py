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

"""The messages of the distribution handshake, version 6 (OTP 23 and newer),
as pure functions over ``bytes``: no sockets, no state.

Layouts are from ``erl_dist_protocol`` ("Distribution Handshake") of OTP 29.
Each function takes or returns one packet without its 2-byte length prefix.
Node names are Latin-1 on the wire, as in ``dist_util`` (``atom_to_binary(Node,
latin1)`` when sending, ``list_to_atom`` of the bytes when receiving): a name
with other characters cannot take part in a handshake with OTP.
Malformed input raises :py:class:`~pyrlang.errors.DistributionError`.
"""

import hmac
import secrets
import struct
from dataclasses import dataclass
from hashlib import md5

from pyrlang.errors import DistributionError

# Size of the MD5 digest in the challenge reply and ack.
DIGEST_SIZE = 16

# 'N', Flags:64, Creation:32, Nlen:16 (the name message, before Name).
_NAME_HEAD = struct.Struct(">cQIH")

# 'N', Flags:64, Challenge:32, Creation:32, Nlen:16 (challenge, before Name).
_CHALLENGE_HEAD = struct.Struct(">cQIIH")

# 'r', Challenge:32 (challenge reply, before Digest).
_REPLY_HEAD = struct.Struct(">cI")

# Statuses of the protocol; "named:" is followed by more fields (PYRL-19).
STATUSES = frozenset(
    {"ok", "ok_simultaneous", "nok", "not_allowed", "alive", "named:", "true", "false"}
)


@dataclass(frozen=True)
class Name:
    """send_name: the initiator introduces itself."""

    flags: int
    creation: int
    name: str


@dataclass(frozen=True)
class Status:
    """recv_status/send_status: the acceptor's verdict, or the initiator's
    true/false answer to "alive".
    """

    status: str


@dataclass(frozen=True)
class Named:
    """Status "named:": the name and creation an acceptor gives to an initiator
    that asked for them with DFLAG_NAME_ME (dynamic node name, OTP 23).
    """

    name: str
    creation: int


@dataclass(frozen=True)
class Challenge:
    """send_challenge: the acceptor introduces itself and challenges the initiator."""

    flags: int
    challenge: int
    creation: int
    name: str


@dataclass(frozen=True)
class ChallengeReply:
    """send_challenge_reply: the initiator's digest and its own challenge."""

    challenge: int
    digest: bytes


@dataclass(frozen=True)
class ChallengeAck:
    """send_challenge_ack: the acceptor's digest of the initiator's challenge."""

    digest: bytes


def new_challenge() -> int:
    """A 32-bit challenge from the system's secure random source."""
    return secrets.randbits(32)


def digest(challenge: int, cookie: str) -> bytes:
    """``md5(Cookie ++ integer_to_list(Challenge))`` as ``dist_util:gen_digest``
    computes it: the cookie's characters are bytes, so it must be Latin-1
    (OTP fails with ``badarg`` on any other cookie).
    """
    try:
        raw = cookie.encode("latin-1")
    except UnicodeEncodeError:
        # The cookie itself stays out of the message and the logs.
        raise DistributionError(
            "The cookie has characters outside Latin-1; "
            "Erlang/OTP cannot use such a cookie"
        ) from None
    return md5(raw + str(challenge).encode("ascii")).digest()


def digest_matches(received: bytes, challenge: int, cookie: str) -> bool:
    """Whether ``received`` is the digest of ``challenge``; the comparison
    takes the same time wherever the first difference is."""
    return hmac.compare_digest(received, digest(challenge, cookie))


def _tag(data: bytes, expected: bytes, what: str) -> None:
    """Check the first byte of a packet."""
    if not data:
        raise DistributionError("Handshake: empty packet where %s is expected" % what)
    if data[:1] == b"n" and expected == b"N":
        raise DistributionError(
            "Handshake: the peer speaks distribution protocol version 5 "
            "('n' message); only version 6 (OTP 23 and newer) is supported"
        )
    if data[:1] != expected:
        raise DistributionError(
            "Handshake: %s ('%s') expected, got a packet starting with %r"
            % (what, expected.decode("ascii"), data[:1])
        )


def _pack_name(name: str) -> bytes:
    """A node name as Latin-1, checked against the 16-bit length field."""
    try:
        raw = name.encode("latin-1")
    except UnicodeEncodeError as e:
        raise DistributionError(
            "Handshake: node name %r has characters outside Latin-1; "
            "Erlang/OTP cannot exchange such a name" % name
        ) from e
    if len(raw) > 0xFFFF:
        raise DistributionError("Handshake: node name of %d bytes" % len(raw))
    return raw


def _unpack_name(data: bytes, offset: int, nlen: int, what: str) -> str:
    """The Name field; bytes after it are allowed and ignored."""
    raw = data[offset : offset + nlen]
    if len(raw) != nlen:
        raise DistributionError(
            "Handshake: %s says the name has %d bytes, %d follow"
            % (what, nlen, len(raw))
        )
    name = raw.decode("latin-1")
    # dist_util:is_name_ok/2 for a static name: Name@Host, both non-empty.
    alive, at, host = name.partition("@")
    if not (alive and at and host) or "@" in host:
        raise DistributionError(
            "Handshake: %s has a bad node name %r" % (what, name[:80])
        )
    return name


def _check_u32(value: int, what: str) -> None:
    if not 0 <= value <= 0xFFFFFFFF:
        raise DistributionError("Handshake: %s %d is not 32-bit" % (what, value))


def encode_name(msg: Name) -> bytes:
    """``'N', Flags:64, Creation:32, Nlen:16, Name``"""
    if not 0 <= msg.flags < 1 << 64:
        raise DistributionError("Handshake: flags %d are not 64-bit" % msg.flags)
    _check_u32(msg.creation, "creation")
    raw = _pack_name(msg.name)
    return _NAME_HEAD.pack(b"N", msg.flags, msg.creation, len(raw)) + raw


def decode_name(data: bytes) -> Name:
    """The initiator's name message.

    :raises DistributionError: malformed"""
    _tag(data, b"N", "the name message")
    if len(data) < _NAME_HEAD.size:
        raise DistributionError("Handshake: name message of %d bytes" % len(data))
    _, flags, creation, nlen = _NAME_HEAD.unpack_from(data)
    name = _unpack_name(data, _NAME_HEAD.size, nlen, "the name message")
    return Name(flags, creation, name)


def encode_status(msg: Status) -> bytes:
    """``'s', Status``"""
    if msg.status not in STATUSES:
        raise DistributionError("Handshake: unknown status %r" % msg.status)
    return b"s" + msg.status.encode("ascii")


def decode_status(data: bytes) -> Status:
    """The status text. For ``named:`` the fields after the colon are read
    with :py:func:`decode_named`."""
    _tag(data, b"s", "a status message")
    if data.startswith(b"snamed:"):
        return Status("named:")
    try:
        status = data[1:].decode("ascii")
    except UnicodeDecodeError:
        status = ""
    if status not in STATUSES:
        raise DistributionError("Handshake: unknown status %r" % data[1:40])
    return Status(status)


def decode_named(data: bytes) -> Named:
    """``'s', "named:", Nlen:16, Name, Creation:32``: the acceptor's answer
    to a name message with ``DFLAG_NAME_ME`` (the name is UTF-8, as
    ``dist_util:send_status`` writes it); bytes after it are ignored."""
    head = b"snamed:"
    if not data.startswith(head) or len(data) < len(head) + 2:
        raise DistributionError("Handshake: status named: cut short")
    (nlen,) = struct.unpack_from(">H", data, len(head))
    start = len(head) + 2
    raw = data[start : start + nlen]
    if len(raw) != nlen or len(data) < start + nlen + 4:
        raise DistributionError("Handshake: status named: cut short")
    try:
        name = raw.decode("utf-8")
    except UnicodeDecodeError as e:
        raise DistributionError("Handshake: status named: bad node name") from e
    alive, at, host = name.partition("@")
    if not (alive and at and host) or "@" in host:
        raise DistributionError(
            "Handshake: status named: has a bad node name %r" % name[:80]
        )
    (creation,) = struct.unpack_from(">I", data, start + nlen)
    return Named(name, creation)


def encode_challenge(msg: Challenge) -> bytes:
    """``'N', Flags:64, Challenge:32, Creation:32, Nlen:16, Name``"""
    if not 0 <= msg.flags < 1 << 64:
        raise DistributionError("Handshake: flags %d are not 64-bit" % msg.flags)
    _check_u32(msg.challenge, "challenge")
    _check_u32(msg.creation, "creation")
    raw = _pack_name(msg.name)
    head = _CHALLENGE_HEAD.pack(b"N", msg.flags, msg.challenge, msg.creation, len(raw))
    return head + raw


def decode_challenge(data: bytes) -> Challenge:
    """The acceptor's challenge message.

    :raises DistributionError: malformed"""
    _tag(data, b"N", "the challenge message")
    if len(data) < _CHALLENGE_HEAD.size:
        raise DistributionError("Handshake: challenge message of %d bytes" % len(data))
    _, flags, challenge, creation, nlen = _CHALLENGE_HEAD.unpack_from(data)
    name = _unpack_name(data, _CHALLENGE_HEAD.size, nlen, "the challenge message")
    return Challenge(flags, challenge, creation, name)


def _check_digest(digest: bytes) -> None:
    if len(digest) != DIGEST_SIZE:
        raise DistributionError(
            "Handshake: a digest has %d bytes, got %d" % (DIGEST_SIZE, len(digest))
        )


def encode_challenge_reply(msg: ChallengeReply) -> bytes:
    """``'r', Challenge:32, Digest:16 bytes``"""
    _check_u32(msg.challenge, "challenge")
    _check_digest(msg.digest)
    return _REPLY_HEAD.pack(b"r", msg.challenge) + msg.digest


def decode_challenge_reply(data: bytes) -> ChallengeReply:
    """The initiator's challenge reply.

    :raises DistributionError: malformed"""
    _tag(data, b"r", "the challenge reply")
    if len(data) != _REPLY_HEAD.size + DIGEST_SIZE:
        raise DistributionError("Handshake: challenge reply of %d bytes" % len(data))
    _, challenge = _REPLY_HEAD.unpack_from(data)
    return ChallengeReply(challenge, data[_REPLY_HEAD.size :])


def encode_challenge_ack(msg: ChallengeAck) -> bytes:
    """``'a', Digest:16 bytes``"""
    _check_digest(msg.digest)
    return b"a" + msg.digest


def decode_challenge_ack(data: bytes) -> ChallengeAck:
    """The acceptor's challenge ack.

    :raises DistributionError: malformed"""
    _tag(data, b"a", "the challenge ack")
    if len(data) != 1 + DIGEST_SIZE:
        raise DistributionError("Handshake: challenge ack of %d bytes" % len(data))
    return ChallengeAck(data[1:])


__all__ = [
    "new_challenge",
    "digest",
    "digest_matches",
    "DIGEST_SIZE",
    "STATUSES",
    "Name",
    "Status",
    "Named",
    "Challenge",
    "ChallengeReply",
    "ChallengeAck",
    "encode_name",
    "decode_name",
    "encode_status",
    "decode_status",
    "decode_named",
    "encode_challenge",
    "decode_challenge",
    "encode_challenge_reply",
    "decode_challenge_reply",
    "encode_challenge_ack",
    "decode_challenge_ack",
]
