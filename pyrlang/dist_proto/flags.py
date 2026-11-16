# Copyright 2018, Erlang Solutions Ltd, and S2HC Sweden AB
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

"""Distribution flags, named and valued as in OTP's
``lib/kernel/include/dist.hrl`` (the header wins where the docs differ).
"""

DFLAG_PUBLISHED = 0x01
""" Visible or hidden node. """

DFLAG_ATOM_CACHE = 0x02
""" Supports atoms sent in batches. """

DFLAG_EXTENDED_REFERENCES = 0x04
""" The node supports encoding/decoding of external references. """

DFLAG_DIST_MONITOR = 0x08
""" The node supports remote monitoring for processes. """

DFLAG_FUN_TAGS = 0x10

DFLAG_DIST_MONITOR_NAME = 0x20
""" The node supports remote monitoring for named processes. """

DFLAG_HIDDEN_ATOM_CACHE = 0x40
DFLAG_NEW_FUN_TAGS = 0x80

DFLAG_EXTENDED_PIDS_PORTS = 0x100
""" The node supports encoding/decoding of external pids and ports. """

DFLAG_EXPORT_PTR_TAG = 0x200
DFLAG_BIT_BINARIES = 0x400
""" The node supports incomplete trailing byte in binaries. """

DFLAG_NEW_FLOATS = 0x800
""" The node supports 8-byte double encoding as IEEE-double. """

DFLAG_UNICODE_IO = 0x1000
DFLAG_DIST_HDR_ATOM_CACHE = 0x2000
DFLAG_SMALL_ATOM_TAGS = 0x4000

DFLAG_INTERNAL_TAGS = 0x8000
""" Used internally by ETS compressed option in Erlang/OTP. """

DFLAG_UTF8_ATOMS = 0x10000

DFLAG_MAP_TAG = 0x20000
""" The node can handle map encoding. """

DFLAG_BIG_CREATION = 0x40000
""" The node can handle NEW_PID, NEW_PORT and NEWER_REFERENCE. """

# Added in OTP 21-22
DFLAG_SEND_SENDER = 0x80000
DFLAG_BIG_SEQTRACE_LABELS = 0x100000

DFLAG_NO_MAGIC = 0x200000
""" Internal for pending connection (BEAM VM internal). """

DFLAG_EXIT_PAYLOAD = 0x400000
""" The node supports additional payload for exit messages,
    DOP_PAYLOAD_MONITOR_P_EXIT, DOP_PAYLOAD_EXIT_TT, DOP_PAYLOAD_EXIT
    otherwise DOP_MONITOR_P_EXIT, DOP_EXIT_TT, DOP_EXIT are used.
"""
DFLAG_FRAGMENTS = 0x800000
""" The node supports fragmentation for large packets. """

DFLAG_HANDSHAKE_23 = 0x1000000
""" The node supports the connection setup handshake (version 6) introduced
    in OTP 23. Mandatory since OTP 25.
"""

DFLAG_UNLINK_ID = 0x2000000
""" The link protocol with UNLINK_ID/UNLINK_ID_ACK (OTP 23.3). Mandatory
    since OTP 26.
"""

DFLAG_MANDATORY_25_DIGEST = 0x4000000
""" Shorthand for all of MANDATORY_DFLAGS_25 (OTP 25). The docs say
    ``1 bsl 36``; dist.hrl has this value, and bit 36 is DFLAG_LOCAL_EXT.
"""

DFLAG_RESERVED = 0xF8000000
""" Bits of the first flag word that have no meaning yet. """

# Second 32-bit flag word.
DFLAG_SPAWN = 1 << 32
""" SPAWN_REQUEST, SPAWN_REPLY and their _TT variants (OTP 23). """

DFLAG_NAME_ME = 1 << 33
""" The initiator asks the acceptor for a dynamic node name (OTP 23). """

DFLAG_V4_NC = 1 << 34
""" 32-bit pid id/serial, 64-bit ports, references of up to 5 words
    (OTP 24). Mandatory since OTP 26.
"""

DFLAG_ALIAS = 1 << 35
""" Process aliases: ALIAS_SEND, ALIAS_SEND_TT (OTP 24). """

DFLAG_LOCAL_EXT = 1 << 36
""" LOCAL_EXT terms; only used inside one node (OTP 26). """

DFLAG_ALTACT_SIG = 1 << 37
""" ALTACT_SIG_SEND: alias, priority, named and exit signals (OTP 28). """

DFLAG_NATIVE_RECORDS = 1 << 38
""" Native records, RECORD_EXT (OTP 29). """

# Names used by Pyrlang before the table followed dist.hrl; kept as aliases.
DFLAG_EXT_REFS = DFLAG_EXTENDED_REFERENCES
DFLAG_EXT_PIDS_PORTS = DFLAG_EXTENDED_PIDS_PORTS
DFLAGS_HANDSHAKE_23 = DFLAG_HANDSHAKE_23

MANDATORY_DFLAGS_25 = (
    DFLAG_EXTENDED_REFERENCES
    | DFLAG_FUN_TAGS
    | DFLAG_EXTENDED_PIDS_PORTS
    | DFLAG_NEW_FUN_TAGS
    | DFLAG_EXPORT_PTR_TAG
    | DFLAG_BIT_BINARIES
    | DFLAG_NEW_FLOATS
    | DFLAG_UTF8_ATOMS
    | DFLAG_MAP_TAG
    | DFLAG_BIG_CREATION
    | DFLAG_HANDSHAKE_23
)
""" Flags a peer must have since OTP 25. """

MANDATORY_DFLAGS_26 = DFLAG_V4_NC | DFLAG_UNLINK_ID
""" Flags that became mandatory in OTP 26. """

DFLAGS_MANDATORY = MANDATORY_DFLAGS_25 | MANDATORY_DFLAGS_26
""" Every flag an OTP 26-29 node requires of its peer. """

DEFAULT_DFLAGS = (
    DFLAG_EXTENDED_REFERENCES
    | DFLAG_EXTENDED_PIDS_PORTS
    | DFLAG_FUN_TAGS
    | DFLAG_NEW_FUN_TAGS
    | DFLAG_EXPORT_PTR_TAG
    | DFLAG_BIT_BINARIES
    | DFLAG_NEW_FLOATS
    | DFLAG_MAP_TAG
    | DFLAG_BIG_CREATION
    | DFLAG_UTF8_ATOMS
    | DFLAG_SMALL_ATOM_TAGS
    | DFLAG_DIST_MONITOR_NAME
    | DFLAG_DIST_MONITOR
    | DFLAG_HANDSHAKE_23
    | DFLAG_UNLINK_ID
    | DFLAG_MANDATORY_25_DIGEST
    | DFLAG_V4_NC
    | DFLAG_SEND_SENDER
    | DFLAG_EXIT_PAYLOAD
    | DFLAG_ALIAS
    | DFLAG_ALTACT_SIG
    | DFLAG_SPAWN
    | DFLAG_NATIVE_RECORDS
    | DFLAG_DIST_HDR_ATOM_CACHE
    | DFLAG_FRAGMENTS
)
""" Default flags value represents current Pyrlang library features
    as a combination of feature bits.
"""


def expand_mandatory_25(flags: int) -> int:
    """Replace the shorthand ``DFLAG_MANDATORY_25_DIGEST`` in a peer's flags
    with the flags it stands for (``dist_util:expand_mandatory_25_flag/1``).
    """
    if flags & DFLAG_MANDATORY_25_DIGEST:
        return flags | MANDATORY_DFLAGS_25
    return flags


def missing_mandatory(flags: int, mandatory: int = DFLAGS_MANDATORY) -> list[str]:
    """Names of the ``mandatory`` flags absent from a peer's ``flags``, lowest
    bit first (``dist_util:check_mandatory/3``). Expand the digest flag first.
    """
    missing = []
    for name, value in _FLAG_NAMES:
        if value & mandatory and not value & flags:
            missing.append(name)
    return missing


# (name, value) of every single-bit flag, lowest bit first, for messages.
_FLAG_NAMES: list[tuple[str, int]] = sorted(
    (
        (_name, _value)
        for _name, _value in list(globals().items())
        if _name.startswith("DFLAG_")
        and isinstance(_value, int)
        and _value & (_value - 1) == 0
        and _name not in ("DFLAG_EXT_REFS", "DFLAG_EXT_PIDS_PORTS")
    ),
    key=lambda pair: pair[1],
)


class DistributionFlags:
    """A class holding an integer with features that are supported
    by this node, and the network cookie.
    """

    def __init__(
        self,
        cookie: str,
        dflags: int = DEFAULT_DFLAGS,
        net_ticktime: float = 60,
        max_fragmented_size: int = 256 * 1024 * 1024,
        dist_buf_busy_limit: int = 1024 * 1024,
        recv_backlog_messages: int = 10_000,
        recv_backlog_bytes: int = 32 * 1024 * 1024,
    ) -> None:
        self.dflags_ = dflags
        self.cookie_ = cookie
        self.max_fragmented_size_ = max_fragmented_size
        """ Most bytes of unfinished fragmented messages held per connection;
            a peer that exceeds it is disconnected. """
        self.dist_buf_busy_limit_ = dist_buf_busy_limit
        """ Bytes waiting to be sent on one connection above which senders
            that await wait; OTP's ``+zdbbl`` (``dist_buf_busy_limit``),
            whose default is the same. """
        self.recv_backlog_messages_ = recv_backlog_messages
        self.recv_backlog_bytes_ = recv_backlog_bytes
        """ Messages, and their bytes, that one connection may have in
            process inboxes before reading from it pauses. """
        self.network_tick_time_ = net_ticktime
        """ Seconds; OTP's kernel parameter net_ticktime. A tick is sent every
            quarter of it on an idle connection, and a peer silent for this
            long (plus up to a quarter) is considered down. Connected nodes
            should use the same value. """

    def set_node_published(self) -> None:
        """Announce the node as visible (not hidden)."""
        self.dflags_ |= DFLAG_PUBLISHED
