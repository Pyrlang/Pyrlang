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

"""The module implements outgoing TCP dist_proto connection (i.e. initiated
by our node to another node with the help of EPMD).
"""

import asyncio
import logging
from typing import Optional

from pyrlang.dist_proto import flags, handshake
from pyrlang.dist_proto.base_dist_protocol import BaseDistProtocol
from pyrlang.errors import (
    ConnectionNotAllowedError,
    DistributionError,
    SimultaneousConnectError,
)

LOG = logging.getLogger(__name__)


class DistClientProtocol(BaseDistProtocol):
    """Handles outgoing connections from our to other nodes."""

    def __init__(self, node_name: str, peer_name: str) -> None:
        """:param peer_name: the node this connection is made to"""
        super().__init__(node_name=node_name)
        self.peer_name_ = peer_name

        self.asked_name_ = False
        """ The name message asked the peer for a node name (DFLAG_NAME_ME). """

        self.given_name_: Optional[handshake.Named] = None
        """ The name and creation the peer gave; adopted by the node once
            the cookie has checked out. """

        self.handshake_done_: asyncio.Future[None] = (
            asyncio.get_running_loop().create_future()
        )
        """ Done when the connection is established; carries the
            DistributionError if the handshake fails. """
        # Nobody may be waiting any more (a cancelled send): mark it seen.
        self.handshake_done_.add_done_callback(
            lambda done: None if done.cancelled() else done.exception()
        )

    def connection_made(self, transport: asyncio.BaseTransport) -> None:
        """The TCP connection is up: send our name."""
        super().connection_made(transport)
        self._send_name()
        self.state_ = self.RECV_STATUS

    def connection_lost(self, exc: Optional[Exception]) -> None:
        """The connection ended; a handshake still under way has failed."""
        state = self.state_
        super().connection_lost(exc)
        if not self.handshake_done_.done():
            self._handshake_failed(
                DistributionError(
                    "%s closed the connection during the handshake (%s); "
                    "a wrong cookie ends like this" % (self.peer_name_, state)
                )
            )

    def _handshake_failed(self, error: DistributionError) -> None:
        if not self.handshake_done_.done():
            self.handshake_done_.set_exception(error)

    def is_pending(self) -> bool:
        """True while the handshake runs: our name was sent and the
        connection is not established yet."""
        return self.transport_ is not None and not self.handshake_done_.done()

    def abandon(self) -> None:
        """Give up this handshake: the peer's own connection to us is used
        instead (simultaneous connect)."""
        self._handshake_failed(
            SimultaneousConnectError(
                "Connection to %s dropped in favour of the one it made to us"
                % self.peer_name_
            )
        )
        self.destroy()

    def on_packet(self, data: bytes) -> bytes:
        """Handle incoming dist_proto packet

        :param data: The packet after the header had been removed
        """

        if self.state_ == self.CONNECTED:
            return self.on_packet_connected(data)

        if self.state_ == self.RECV_STATUS:
            return self.on_packet_recvstatus(data)

        if self.state_ == self.RECV_CHALLENGE:
            return self.on_packet_recvchallenge(data)

        # The only state left: destroy() stops packets for a closed connection.
        return self.on_packet_recvchallenge_ack(data)

    def _send_name(self) -> None:
        """Create and send first welcome packet."""
        n = self.get_node()
        if n.dist_.name_pending_:
            # A node without a name sends its host only and creation 0, and
            # is hidden (dist_util:publish_flag and send_name).
            self.asked_name_ = True
            msg = handshake.Name(
                flags=(n.node_opts_.dflags_ & ~flags.DFLAG_PUBLISHED)
                | flags.DFLAG_NAME_ME,
                creation=0,
                name=n.dist_.host_,
            )
        else:
            msg = handshake.Name(
                flags=n.node_opts_.dflags_,
                creation=n.dist_.creation_,
                name=self.node_name_,
            )
        LOG.info("send_name %s", msg)
        self._send_packet2(handshake.encode_name(msg))

    def on_packet_recvstatus(self, data: bytes) -> bytes:
        """The acceptor's verdict on our name (``dist_util:recv_status``)."""
        status = handshake.decode_status(data).status

        if self.asked_name_:
            if status == "not_allowed":
                raise ConnectionNotAllowedError(
                    "%s answered not_allowed: it gives no dynamic node names "
                    "to this node" % self.peer_name_
                )
            if status != "named:":
                return self.raise_protocol_error(
                    "Handshake status %r where named: is expected" % status
                )
            named = handshake.decode_named(data)
            host = self.get_node().dist_.host_
            if named.name.partition("@")[2] != host:
                return self.raise_protocol_error(
                    "%s named this node %s, which is not on host %s"
                    % (self.peer_name_, named.name, host)
                )
            self.given_name_ = named
            self.state_ = self.RECV_CHALLENGE
            return b""

        if status in ("ok", "ok_simultaneous"):
            self.state_ = self.RECV_CHALLENGE
            return b""

        if status == "alive":
            # The peer still holds a connection to this node that we do not
            # have (it broke on our side only): the new one replaces it.
            self._send_packet2(handshake.encode_status(handshake.Status("true")))
            self.state_ = self.RECV_CHALLENGE
            return b""

        if status == "nok":
            # Simultaneous connect and the peer's own attempt goes on; this
            # connection ends without it being an error of the peer.
            LOG.info("Status nok from %s: its connection to us wins", self.peer_name_)
            self._handshake_failed(
                SimultaneousConnectError(
                    "%s answered nok: it is connecting to us at the same time"
                    % self.peer_name_
                )
            )
            self.destroy()
            return b""

        if status == "not_allowed":
            raise ConnectionNotAllowedError(
                "%s answered not_allowed: this node lacks a distribution flag "
                "it requires, or it does not allow this node" % self.peer_name_
            )

        # named: (not asked for), true, false
        return self.raise_protocol_error(
            "Handshake status %r is not expected here" % status
        )

    def on_packet_recvchallenge(self, data: bytes) -> bytes:
        """The peer's challenge: answer it and challenge the peer."""
        msg = handshake.decode_challenge(data)
        if msg.name != self.peer_name_:
            return self.raise_protocol_error(
                "Connected to %s but the challenge comes from %s"
                % (self.peer_name_, msg.name)
            )
        self.peer_flags_ = flags.expand_mandatory_25(msg.flags)
        missing = flags.missing_mandatory(self.peer_flags_)
        if missing:
            return self.raise_protocol_error(
                "Connection attempt to node %s aborted since it cannot handle %s"
                % (self.peer_name_, missing)
            )

        self._send_challenge_reply(msg.challenge)

        self.state_ = self.RECV_CHALLENGE_ACK
        return b""

    def _send_challenge_reply(self, challenge: int) -> None:
        digest = self.make_digest(challenge, self.get_node().get_cookie())
        self.my_challenge_ = handshake.new_challenge()

        reply = handshake.ChallengeReply(challenge=self.my_challenge_, digest=digest)
        return self._send_packet2(handshake.encode_challenge_reply(reply))

    def on_packet_recvchallenge_ack(self, data: bytes) -> bytes:
        """The peer's answer to our challenge: the connection is set up if it
        is right."""
        msg = handshake.decode_challenge_ack(data)
        if self.my_challenge_ is None:
            return self.raise_protocol_error(
                "Receive challenge: Challenge was not set [internal error]"
            )
        if not self.check_digest(
            digest=msg.digest,
            challenge=self.my_challenge_,
            cookie=self.get_node().get_cookie(),
        ):
            return self.raise_protocol_error("Handshake digest verification failed")

        if self.given_name_ is not None:
            # As dist_util: the node takes its name when the connection is up.
            self.get_node().adopt_name(self.given_name_.name, self.given_name_.creation)
            self.node_name_ = self.given_name_.name
        self.packet_len_size_ = 4
        self.state_ = self.CONNECTED
        self.report_dist_connected()
        self.handshake_done_.set_result(None)

        LOG.info("Outgoing dist connection: established with %s", self.peer_name_)
        return b""
