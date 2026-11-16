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

"""Messages of an established connection, as pure functions over ``bytes``:
splitting a packet's content into control message and payload, and
checking the control message's shape ("Protocol between Connected Nodes" in
``erl_dist_protocol``). A peer's bytes are untrusted: everything wrong
raises :py:class:`~pyrlang.errors.DistributionError`, and the caller closes
that connection.
"""

from collections.abc import Sequence
from dataclasses import dataclass
from typing import Any, Callable, Optional

from term import codec
from term.atom import Atom
from term.list import ImproperList
from term.pid import Pid
from term.reference import Reference

from pyrlang.errors import DistributionError

# Control message numbers this node acts on.
LINK = 1
SEND = 2
EXIT = 3
UNLINK = 4  # obsolete since OTP 26, replaced by UNLINK_ID
REG_SEND = 6
EXIT2 = 8
MONITOR_P = 19
DEMONITOR_P = 20
MONITOR_P_EXIT = 21
SEND_TT = 12  # the _TT forms carry a seq_trace token
EXIT_TT = 13
REG_SEND_TT = 16
EXIT2_TT = 18
SEND_SENDER = 22  # OTP 21 (DFLAG_SEND_SENDER): SEND with the sender's pid
SEND_SENDER_TT = 23
PAYLOAD_EXIT = 24  # OTP 22 (DFLAG_EXIT_PAYLOAD): the reason is the payload
PAYLOAD_EXIT_TT = 25
PAYLOAD_EXIT2 = 26
PAYLOAD_EXIT2_TT = 27
PAYLOAD_MONITOR_P_EXIT = 28
SPAWN_REQUEST = 29  # OTP 23 (DFLAG_SPAWN): erlang:spawn_request/5
SPAWN_REQUEST_TT = 30
SPAWN_REPLY = 31
ALIAS_SEND = 33  # OTP 24 (DFLAG_ALIAS): a message to a process alias
ALIAS_SEND_TT = 34
UNLINK_ID = 35  # OTP 23.3, mandatory since OTP 26 (DFLAG_UNLINK_ID)
UNLINK_ID_ACK = 36
ALTACT_SIG_SEND = 37  # OTP 28 (DFLAG_ALTACT_SIG): alternate action signals

# Bits of the Flags element of ALTACT_SIG_SEND (OTP 28); other bits are
# reserved and ignored.
ALTACT_SIG_FLG_PRIO = 1  # a priority signal
ALTACT_SIG_FLG_TOKEN = 2  # the control tuple has a trace token as element 5
ALTACT_SIG_FLG_ALIAS = 4  # To is a reference (a process alias)
ALTACT_SIG_FLG_NAME = 8  # To is an atom (a registered name)
ALTACT_SIG_FLG_EXIT = 16  # an exit signal; a message otherwise

# Bits of the Flags element of SPAWN_REPLY: what was set up between the
# requesting process and the new one.
SPAWN_REPLY_FLAG_LINK = 1
SPAWN_REPLY_FLAG_MONITOR = 2

# Largest unlink id; ids start at 1.
_MAX_UNLINK_ID = (1 << 64) - 1

# Spawn options that come as {Name, Value}: all that erts_parse_spawn_opts
# of OTP 29 takes from another node. Only link and monitor mean something
# to a Python process.
_SPAWN_OPTION_NAMES = frozenset(
    {
        "link",
        "monitor",
        "priority",
        "async_dist",
        "message_queue_data",
        "min_heap_size",
        "max_heap_size",
        "min_bin_vheap_size",
        "fullsweep_after",
        "scheduler",
    }
)


def _any(value: Any) -> bool:
    return True


def _pid(value: Any) -> bool:
    return isinstance(value, Pid)


def _atom(value: Any) -> bool:
    return isinstance(value, Atom)


def _pid_or_name(value: Any) -> bool:
    return isinstance(value, (Pid, Atom))


def _ref(value: Any) -> bool:
    return isinstance(value, Reference)


def _unlink_id(value: Any) -> bool:
    return type(value) is int and 1 <= value <= _MAX_UNLINK_ID


def _mfa(value: Any) -> bool:
    return (
        type(value) is tuple
        and len(value) == 3
        and isinstance(value[0], Atom)
        and isinstance(value[1], Atom)
        and type(value[2]) is int
    )


def _proper_list(value: Any) -> bool:
    # A list of small integers is decoded as a str (and an Atom is a str).
    return isinstance(value, (list, str)) and not isinstance(
        value, (ImproperList, Atom)
    )


# What a control message must look like: its name, a check per element after
# the number, and whether a payload (the message) follows it.
@dataclass(frozen=True)
class _Shape:
    name: str
    fields: tuple[Callable[[Any], bool], ...]
    payload: bool = False


_SHAPES: dict[int, _Shape] = {
    LINK: _Shape("LINK", (_pid, _pid)),
    SEND: _Shape("SEND", (_any, _pid), payload=True),
    EXIT: _Shape("EXIT", (_pid, _pid, _any)),
    UNLINK: _Shape("UNLINK", (_pid, _pid)),
    REG_SEND: _Shape("REG_SEND", (_pid, _any, _atom), payload=True),
    EXIT2: _Shape("EXIT2", (_pid, _pid, _any)),
    MONITOR_P: _Shape("MONITOR_P", (_pid, _pid_or_name, _ref)),
    DEMONITOR_P: _Shape("DEMONITOR_P", (_pid, _pid_or_name, _ref)),
    MONITOR_P_EXIT: _Shape("MONITOR_P_EXIT", (_pid_or_name, _pid, _ref, _any)),
    SEND_TT: _Shape("SEND_TT", (_any, _pid, _any), payload=True),
    EXIT_TT: _Shape("EXIT_TT", (_pid, _pid, _any, _any)),
    REG_SEND_TT: _Shape("REG_SEND_TT", (_pid, _any, _atom, _any), payload=True),
    EXIT2_TT: _Shape("EXIT2_TT", (_pid, _pid, _any, _any)),
    SEND_SENDER: _Shape("SEND_SENDER", (_pid, _pid), payload=True),
    SEND_SENDER_TT: _Shape("SEND_SENDER_TT", (_pid, _pid, _any), payload=True),
    PAYLOAD_EXIT: _Shape("PAYLOAD_EXIT", (_pid, _pid), payload=True),
    PAYLOAD_EXIT_TT: _Shape("PAYLOAD_EXIT_TT", (_pid, _pid, _any), payload=True),
    PAYLOAD_EXIT2: _Shape("PAYLOAD_EXIT2", (_pid, _pid), payload=True),
    PAYLOAD_EXIT2_TT: _Shape("PAYLOAD_EXIT2_TT", (_pid, _pid, _any), payload=True),
    PAYLOAD_MONITOR_P_EXIT: _Shape(
        "PAYLOAD_MONITOR_P_EXIT", (_pid_or_name, _pid, _ref), payload=True
    ),
    SPAWN_REQUEST: _Shape(
        "SPAWN_REQUEST", (_ref, _pid, _pid, _mfa, _proper_list), payload=True
    ),
    SPAWN_REQUEST_TT: _Shape(
        "SPAWN_REQUEST_TT", (_ref, _pid, _pid, _mfa, _proper_list, _any), payload=True
    ),
    # OTP does not look at the sender of an alias message (dist.c).
    ALIAS_SEND: _Shape("ALIAS_SEND", (_any, _ref), payload=True),
    ALIAS_SEND_TT: _Shape("ALIAS_SEND_TT", (_any, _ref, _any), payload=True),
    UNLINK_ID: _Shape("UNLINK_ID", (_unlink_id, _pid, _pid)),
    UNLINK_ID_ACK: _Shape("UNLINK_ID_ACK", (_unlink_id, _pid, _pid)),
}


def _check_altact(control: tuple[Any, ...]) -> None:
    """``{37, Flags, SenderPid, To}`` or ``{37, Flags, SenderPid, To, Token}``
    as dist.c of OTP 29 checks it: the tuple may grow, unknown flag bits
    are ignored, and what ``To`` must be follows from the flags."""
    if len(control) < 4:
        raise DistributionError(
            "ALTACT_SIG_SEND has 4 elements or more, got %d" % len(control)
        )
    flags, sender, to = control[1], control[2], control[3]
    if type(flags) is not int or flags < 0:
        raise DistributionError("ALTACT_SIG_SEND: the flags are %r" % (flags,))
    if not isinstance(sender, Pid):
        raise DistributionError(
            "ALTACT_SIG_SEND: the sender is a %s" % type(sender).__name__
        )
    if flags & ALTACT_SIG_FLG_TOKEN and len(control) < 5:
        raise DistributionError("ALTACT_SIG_SEND: the token is missing")
    if flags & ALTACT_SIG_FLG_ALIAS:
        wanted: type = Reference
        if flags & ALTACT_SIG_FLG_NAME:
            raise DistributionError("ALTACT_SIG_SEND: both to an alias and a name")
    elif flags & ALTACT_SIG_FLG_NAME:
        wanted = Atom
    else:
        wanted = Pid
    if not isinstance(to, wanted):
        raise DistributionError(
            "ALTACT_SIG_SEND with flags %d: the receiver is a %s"
            % (flags & 0xFF, type(to).__name__)
        )


# Control messages of the protocol that this node does not act on: a peer
# may send them without us having asked (group leaders) or they belong to
# flags we do not advertise. They are logged and dropped.
NOT_HANDLED: dict[int, str] = {
    5: "NODE_LINK",
    7: "GROUP_LEADER",
    31: "SPAWN_REPLY",
    32: "SPAWN_REPLY_TT",
}


def _decode_term(
    data: bytes,
    atoms: Optional[Sequence[str]],
    options: Callable[[], dict[str, Any]],
) -> tuple[Any, bytes]:
    """One term of a packet and the bytes after it. With ``atoms`` (the
    packet had a distribution header) the term has no 131 byte and its
    ATOM_CACHE_REFs index ``atoms``."""
    opts = options()
    if atoms is None:
        return codec.binary_to_term(data, opts)
    opts["atom_cache"] = atoms
    return codec.binary_to_term_2(data, opts)


def split_message(
    data: bytes,
    atoms: Optional[Sequence[str]],
    options: Callable[[], dict[str, Any]],
) -> tuple[Any, Optional[bytes]]:
    """Split a control message with its optional payload into the decoded
    control term and the payload's bytes.

    :param data: a packet's content after ``'p'`` or after its distribution
        header (:py:class:`pyrlang.dist_proto.dist_header.Message`)
    :param atoms: the atoms of the distribution header; None for
        pass-through
    :param options: gives a new decode options dict per call
    :return: control term, and the encoded payload or None if there is none
    """
    try:
        control, tail = _decode_term(data, atoms, options)
    except codec.PyCodecError as e:
        raise DistributionError("Undecodable control message: %s" % e) from e
    return control, (tail if tail else None)


def decode_payload(
    payload: bytes,
    atoms: Optional[Sequence[str]],
    options: Callable[[], dict[str, Any]],
) -> Any:
    """The message that follows a control message; nothing may follow it."""
    try:
        message, tail = _decode_term(payload, atoms, options)
    except codec.PyCodecError as e:
        raise DistributionError("Undecodable message: %s" % e) from e
    if tail:
        raise DistributionError("%d bytes after the message of a packet" % len(tail))
    return message


def plain_form(control: tuple[Any, ...], message: Any) -> tuple[tuple[Any, ...], Any]:
    """A checked control message and its payload reduced to the few forms
    the node acts on: an exit reason sent as payload goes back into the
    control tuple (24-28 become ``EXIT``, ``EXIT2``, ``MONITOR_P_EXIT``),
    trace tokens are dropped (see :py:func:`without_token`), and an
    alternate action signal (37) becomes the send or ``EXIT2`` it stands
    for; its priority is dropped, and the receiver of such an ``EXIT2``
    may be an alias or a name.

    :return: control message, and the message or None
    """
    number = control[0]
    if number == ALTACT_SIG_SEND:  # {37, Flags, SenderPid, To[, Token]}
        flags, sender, to = control[1], control[2], control[3]
        if flags & ALTACT_SIG_FLG_EXIT:
            # Like exit/2, but To may also be an alias or a name.
            return (EXIT2, sender, to, message), None
        if flags & ALTACT_SIG_FLG_ALIAS:
            return (ALIAS_SEND, sender, to), message
        if flags & ALTACT_SIG_FLG_NAME:
            return (REG_SEND, sender, Atom(""), to), message
        return (SEND_SENDER, sender, to), message
    if number in (PAYLOAD_EXIT, PAYLOAD_EXIT_TT):  # {24|25, From, To[, Token]}
        return (EXIT, control[1], control[2], message), None
    if number in (PAYLOAD_EXIT2, PAYLOAD_EXIT2_TT):  # {26|27, From, To[, Token]}
        return (EXIT2, control[1], control[2], message), None
    if number == PAYLOAD_MONITOR_P_EXIT:  # {28, FromProc, ToPid, Ref}
        return (MONITOR_P_EXIT, control[1], control[2], control[3], message), None
    return without_token(control), message


def without_token(control: tuple[Any, ...]) -> tuple[Any, ...]:
    """The token-free form of a checked control message: this node does not
    take part in sequential tracing, so the token of a ``_TT`` message is
    dropped and the message handled as its plain counterpart."""
    number = control[0]
    if number == SEND_TT:  # {12, Unused, ToPid, Token}
        return (SEND, control[1], control[2])
    if number == EXIT_TT:  # {13, FromPid, ToPid, Token, Reason}
        return (EXIT, control[1], control[2], control[4])
    if number == REG_SEND_TT:  # {16, FromPid, Unused, ToName, Token}
        return (REG_SEND, control[1], control[2], control[3])
    if number == EXIT2_TT:  # {18, FromPid, ToPid, Token, Reason}
        return (EXIT2, control[1], control[2], control[4])
    if number == SEND_SENDER_TT:  # {23, FromPid, ToPid, Token}
        return (SEND_SENDER, control[1], control[2])
    if number == ALIAS_SEND_TT:  # {34, FromPid, Alias, Token}
        return (ALIAS_SEND, control[1], control[2])
    if number == SPAWN_REQUEST_TT:  # {30, ReqId, From, GL, MFA, Opts, Token}
        return (SPAWN_REQUEST,) + control[1:6]
    return control


def spawn_options(options: Any) -> Optional[tuple[bool, bool]]:
    """What the option list of a checked ``SPAWN_REQUEST`` asks for.

    :return: (link, monitor), or None if an option is not one a node may
        send (the request is then answered with the error ``badopt``)
    """
    if not isinstance(options, list):
        return None  # a str: a list of integers
    link = monitor = False
    for option in options:
        if type(option) is tuple and len(option) == 2:
            name = option[0]
            if not isinstance(name, Atom) or name not in _SPAWN_OPTION_NAMES:
                return None
        elif isinstance(option, Atom) and option in ("link", "monitor"):
            name = option
        else:
            return None
        link = link or name == "link"
        monitor = monitor or name == "monitor"
    return link, monitor


def check_control(control: Any, has_payload: bool) -> bool:
    """Check a control message's number, arity, element types and whether
    it may or must carry a payload.

    :return: True if this node acts on the message, False if it is a valid
        message of the protocol that is to be dropped
    """
    if type(control) is not tuple or not control:
        raise DistributionError("A control message must be a non-empty tuple")
    number = control[0]
    if type(number) is not int:
        raise DistributionError("A control message must start with its number")
    if number == ALTACT_SIG_SEND:
        _check_altact(control)
        if not has_payload:
            raise DistributionError("ALTACT_SIG_SEND needs its data after it")
        return True
    shape = _SHAPES.get(number)
    if shape is None:
        if number in NOT_HANDLED:
            return False
        raise DistributionError("Unknown control message number %d" % number)
    if len(control) != 1 + len(shape.fields):
        raise DistributionError(
            "%s has %d elements, got %d"
            % (shape.name, 1 + len(shape.fields), len(control))
        )
    for position, (check, value) in enumerate(zip(shape.fields, control[1:]), 2):
        if not check(value):
            raise DistributionError(
                "%s: element %d is a %s" % (shape.name, position, type(value).__name__)
            )
    if has_payload != shape.payload:
        raise DistributionError(
            "%s %s a message after it"
            % (shape.name, "needs" if shape.payload else "cannot have")
        )
    return True


__all__ = [
    "LINK",
    "SEND",
    "EXIT",
    "UNLINK",
    "REG_SEND",
    "EXIT2",
    "MONITOR_P",
    "DEMONITOR_P",
    "MONITOR_P_EXIT",
    "SEND_TT",
    "EXIT_TT",
    "REG_SEND_TT",
    "EXIT2_TT",
    "SEND_SENDER",
    "SEND_SENDER_TT",
    "PAYLOAD_EXIT",
    "PAYLOAD_EXIT_TT",
    "PAYLOAD_EXIT2",
    "PAYLOAD_EXIT2_TT",
    "PAYLOAD_MONITOR_P_EXIT",
    "SPAWN_REQUEST",
    "SPAWN_REQUEST_TT",
    "SPAWN_REPLY",
    "SPAWN_REPLY_FLAG_LINK",
    "SPAWN_REPLY_FLAG_MONITOR",
    "spawn_options",
    "ALIAS_SEND",
    "ALIAS_SEND_TT",
    "UNLINK_ID",
    "UNLINK_ID_ACK",
    "ALTACT_SIG_SEND",
    "ALTACT_SIG_FLG_PRIO",
    "ALTACT_SIG_FLG_TOKEN",
    "ALTACT_SIG_FLG_ALIAS",
    "ALTACT_SIG_FLG_NAME",
    "ALTACT_SIG_FLG_EXIT",
    "NOT_HANDLED",
    "plain_form",
    "without_token",
    "split_message",
    "decode_payload",
    "check_control",
]
