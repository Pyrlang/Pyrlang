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

"""The module represents EPMD connection and implements the protocol.
EPMD is a daemon application, part of Erlang/OTP which registers Erlang
nodes on the local machine and helps nodes finding each other.

Message layouts are in "EPMD Protocol" of ``erl_dist_protocol``; the names
are those of OTP 29.
"""

import asyncio
import logging
import os
import struct
from dataclasses import dataclass
from typing import TYPE_CHECKING, Optional

from pyrlang.dist_proto import version
from pyrlang.errors import EPMDClientError, EPMDConnectionError

if TYPE_CHECKING:
    # By module, so that the documentation can tell the class from its
    # re-export pyrlang.dist_proto.ErlangDistribution.
    from pyrlang.dist_proto import distribution

LOG = logging.getLogger(__name__)

# NodeType of ALIVE2_REQ and PORT2_RESP: 77 is a normal (visible) Erlang
# node, 72 a hidden node (C nodes and the like).
NODE_NORMAL = 77
NODE_HIDDEN = 72

# Message tags, named as in OTP 29.
EPMD_ALIVE2_REQ = 120
EPMD_ALIVE2_RESP = 121  # 16-bit creation
EPMD_ALIVE2_X_RESP = 118  # 32-bit creation (OTP 23)
EPMD_PORT2_REQ = 122
EPMD_PORT2_RESP = 119

DIST_PROTOCOL = 0  # 0 = TCP/IP

EPMD_DEFAULT_PORT = 4369

# Seconds every wait for EPMD may take: connecting, a reply.
EPMD_TIMEOUT = 5.0

# The fixed part of a successful PORT2_RESP after its tag and result:
# PortNo:16, NodeType:8, Protocol:8, HighestVersion:16, LowestVersion:16,
# Nlen:16.
_PORT2_FIXED = struct.Struct(">HBBHHH")

# Longest PORT2_RESP: tag, result, the fixed part, a name and Elen:16, Extra.
_PORT2_MAX = 2 + _PORT2_FIXED.size + 0xFFFF + 2 + 0xFFFF


def epmd_port() -> int:
    """The EPMD port: ``ERL_EPMD_PORT`` if set (as for ``erl``), else 4369."""
    value = os.environ.get("ERL_EPMD_PORT")
    if not value:
        return EPMD_DEFAULT_PORT
    try:
        port = int(value)
    except ValueError:
        raise EPMDClientError("ERL_EPMD_PORT is not a port number: %r" % value)
    if not 0 < port < 65536:
        raise EPMDClientError("ERL_EPMD_PORT is out of range: %d" % port)
    return port


def _alive_name(name: str) -> bytes:
    """The part of a node name before ``@`` as EPMD wants it: UTF-8 (OTP's
    ``epmd`` refuses anything else; OTP itself only allows ``[0-9A-Za-z_-]``
    there, see ``net_kernel:valid_name_head/1``)."""
    return name.encode("utf-8")


def encode_alive2_req(
    port: int,
    node_type: int,
    alive: str,
    highest: int = version.DIST_VSN_MAX,
    lowest: int = version.DIST_VSN_MIN,
    extra: bytes = b"",
) -> bytes:
    """``EPMD_ALIVE2_REQ`` without its 2-byte length: ``120, PortNo:16,
    NodeType:8, Protocol:8, HighestVersion:16, LowestVersion:16, Nlen:16,
    NodeName, Elen:16, Extra``.

    :param alive: the node name without ``@host``
    """
    name = _alive_name(alive)
    if len(name) > 0xFFFF or len(extra) > 0xFFFF:
        raise EPMDClientError("Node name or extra data too long for EPMD")
    return (
        struct.pack(
            ">BHBBHHH",
            EPMD_ALIVE2_REQ,
            port,
            node_type,
            DIST_PROTOCOL,
            highest,
            lowest,
            len(name),
        )
        + name
        + struct.pack(">H", len(extra))
        + extra
    )


@dataclass(frozen=True)
class Port2Resp:
    """What EPMD knows about a registered node (a successful EPMD_PORT2_RESP)."""

    port: int
    node_type: int
    protocol: int
    highest_version: int
    lowest_version: int
    name: bytes
    extra: bytes


def decode_port2_resp(data: bytes) -> Optional[Port2Resp]:
    """Decode ``EPMD_PORT2_RESP``: ``119, Result`` and for result 0
    ``PortNo:16, NodeType:8, Protocol:8, HighestVersion:16,
    LowestVersion:16, Nlen:16, NodeName, Elen:16, Extra``.

    :return: None if EPMD does not know the node (``Result`` > 0)
    :raises EPMDConnectionError: for anything else than such a response
    """
    if len(data) < 2 or data[0] != EPMD_PORT2_RESP:
        raise EPMDConnectionError(
            "EPMD answered a port request with %d bytes starting %r"
            % (len(data), data[:2])
        )
    if data[1] != 0:
        return None
    if len(data) < 2 + _PORT2_FIXED.size:
        raise EPMDConnectionError("EPMD's port response is cut short")
    port, node_type, protocol, highest, lowest, nlen = _PORT2_FIXED.unpack_from(data, 2)
    pos = 2 + _PORT2_FIXED.size
    if len(data) < pos + nlen:
        raise EPMDConnectionError("EPMD's port response is cut short in the name")
    name = data[pos : pos + nlen]
    pos += nlen
    extra = b""
    # Elen and Extra are read if present; bytes after them are ignored.
    if len(data) >= pos + 2:
        (elen,) = struct.unpack_from(">H", data, pos)
        extra = data[pos + 2 : pos + 2 + elen]
        if len(extra) < elen:
            raise EPMDConnectionError("EPMD's port response is cut short in Extra")
    return Port2Resp(port, node_type, protocol, highest, lowest, name, extra)


class EPMDClient(asyncio.Protocol):
    """An EPMD client connection which registers ourselves in EPMD and can
    do other queries.
    """

    def __init__(self, port: Optional[int] = None) -> None:
        """:param port: EPMD port; default from :py:func:`epmd_port`."""
        self.host_ = "127.0.0.1"
        """ The local EPMD is always located on the local host. """

        self.port_ = epmd_port() if port is None else port
        """ The local EPMD's port. """

        self.reader_: Optional[asyncio.StreamReader] = None
        self.writer_: Optional[asyncio.StreamWriter] = None

    def close(self) -> None:
        """Closing EPMD connection removes the node from available EPMD nodes
        list. Safe before ``connect`` and when called again.
        """
        if self.writer_ is not None:
            LOG.info("Closing EPMD socket")
            self.writer_.close()
            self.writer_ = None
            self.reader_ = None

    async def connect(self) -> bool:
        """Establish the long running connection to the local EPMD.

        :return: True
        :raises EPMDConnectionError: EPMD cannot be reached within
            ``EPMD_TIMEOUT`` seconds
        """
        LOG.info("Connecting to EPMD %s:%d", self.host_, self.port_)
        try:
            self.reader_, self.writer_ = await asyncio.wait_for(
                asyncio.open_connection(host=self.host_, port=self.port_),
                EPMD_TIMEOUT,
            )
        except (OSError, TimeoutError) as e:
            raise EPMDConnectionError(
                "Cannot connect to EPMD at %s:%d (%s). Is the local EPMD "
                "running? Try `epmd -daemon`" % (self.host_, self.port_, e or "timeout")
            ) from e
        LOG.info("EPMD socket connected")
        return True

    async def alive2(self, dist: "distribution.ErlangDistribution") -> bool:
        """Register the node in EPMD (``EPMD_ALIVE2_REQ``): a hidden node as
        type 72, a visible one as 77.

        :param dist: The distribution object from the node
        :return: True
        :raises EPMDConnectionError: EPMD refused the name (it is in use),
            closed the connection or did not answer in time
        """
        if dist.in_port_ is None or self.writer_ is None:
            raise EPMDClientError("alive2 needs a listening node and connect()")
        node_type = NODE_HIDDEN if dist.hidden_ else NODE_NORMAL
        request = encode_alive2_req(
            dist.in_port_, node_type, dist.node_name_.split("@")[0]
        )
        LOG.debug("sending ALIVE2 req n=%s (%s)", dist.node_name_, node_type)
        self.writer_.write(struct.pack(">H", len(request)) + request)
        creation = await self._read_alive2_reply(dist.node_name_)
        # The node keeps the creation it chose at start: its first pids
        # exist before EPMD answers.
        LOG.info("Registered in EPMD (it offers creation %d)", creation)
        return True

    async def _read_alive2_reply(self, node_name: str) -> int:
        """Read the reply to ``EPMD_ALIVE2_REQ``: ``121, Result,
        Creation:16`` or, from an EPMD of OTP 23 or newer, ``118, Result,
        Creation:32``.

        :return: the creation; the connection stays open
        """
        if self.reader_ is None:
            raise EPMDClientError("No EPMD connection [internal error]")
        try:
            async with asyncio.timeout(EPMD_TIMEOUT):
                tag, result = await self.reader_.readexactly(2)
                if tag not in (EPMD_ALIVE2_RESP, EPMD_ALIVE2_X_RESP):
                    raise EPMDConnectionError(
                        "EPMD answered the registration with tag %d" % tag
                    )
                if result != 0:
                    raise EPMDConnectionError(
                        "EPMD refused to register %s (result %d): the name "
                        "is probably in use" % (node_name, result)
                    )
                size = 2 if tag == EPMD_ALIVE2_RESP else 4
                return int.from_bytes(await self.reader_.readexactly(size), "big")
        except asyncio.IncompleteReadError as e:
            raise EPMDConnectionError(
                "EPMD closed the connection instead of registering %s" % node_name
            ) from e
        except TimeoutError as e:
            raise EPMDConnectionError(
                "EPMD did not answer the registration of %s within %s s"
                % (node_name, EPMD_TIMEOUT)
            ) from e
        except OSError as e:
            raise EPMDConnectionError("EPMD connection failed: %s" % e) from e

    @staticmethod
    async def query_node(
        node_name: str, port: Optional[int] = None
    ) -> Optional[tuple[str, int]]:
        """Query EPMD about the port to the given node.

        :param node_name: String with node "name@ip" or "name@hostname"
        :param port: EPMD port on that host; default from :py:func:`epmd_port`
        :return: Host (the address EPMD answered on) and port (where the
            node is), or None if not found
        :throws EPMDClientError: if something is wrong with input
        :throws EPMDConnectionError: if EPMD on that host cannot be reached
            or answers nonsense, or the node does not speak distribution
            protocol version 6 (OTP 23 and newer)
        """
        r_name, at, r_host = node_name.partition("@")
        if not at or not r_name or not r_host or "@" in r_host:
            raise EPMDClientError("Node name %r is not name@host" % node_name)

        request = bytes([EPMD_PORT2_REQ]) + _alive_name(r_name)
        r_ip, resp = await EPMDClient._fire_forget_query(
            r_host, request, epmd_port() if port is None else port
        )
        found = decode_port2_resp(resp)
        if found is None:
            LOG.info("EPMD: Node '%s' is not known to EPMD on %s", node_name, r_ip)
            return None

        LOG.info(
            "EPMD: Node %s is at %s:%d (type=%d proto=%d)",
            node_name,
            r_ip,
            found.port,
            found.node_type,
            found.protocol,
        )
        versions = (found.highest_version, found.lowest_version)
        if not version.dist_version_check(versions):
            raise EPMDConnectionError(
                "Remote node %s speaks distribution protocol versions %d..%d; "
                "only version %d (OTP 23 and newer) is supported"
                % (node_name, versions[1], versions[0], version.DIST_VSN_MAX)
            )
        return r_ip, found.port

    @staticmethod
    async def _fire_forget_query(
        host: str, query: bytes, port: int
    ) -> tuple[str, bytes]:
        """Connect to the EPMD on ``host`` (resolved without blocking the
        loop), send the query, read until EPMD closes, disconnect.

        :return: the address that was connected to, and the response
        """
        where = "EPMD at %s:%d" % (host, port)
        writer = None
        try:
            async with asyncio.timeout(EPMD_TIMEOUT):
                reader, writer = await asyncio.open_connection(host=host, port=port)
                address: str = writer.get_extra_info("peername")[0]
                writer.write(struct.pack(">H", len(query)) + query)
                # EPMD closes after the response; nothing longer than the
                # longest response is read.
                result = await reader.read(_PORT2_MAX + 1)
                while len(result) <= _PORT2_MAX:
                    more = await reader.read(_PORT2_MAX + 1 - len(result))
                    if not more:
                        break
                    result += more
        except TimeoutError as e:
            raise EPMDConnectionError(
                "No answer from %s within %s s" % (where, EPMD_TIMEOUT)
            ) from e
        except OSError as e:
            # Name resolution (socket.gaierror) and connection errors.
            raise EPMDConnectionError("Cannot reach %s: %s" % (where, e)) from e
        finally:
            if writer is not None:
                writer.close()
        if len(result) > _PORT2_MAX:
            raise EPMDConnectionError("%s sent an overlong response" % where)
        return address, result


__all__ = ["EPMDClient", "epmd_port"]
