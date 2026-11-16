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

"""The module implements incoming TCP dist_proto protocol (i.e. initiated
by another node with the help of EPMD). Protocol only performs handling of
incoming data, the socket is handled by the Async Engine (pyrlang.async).
"""

import logging
from typing import Optional

from pyrlang.dist_proto import flags, handshake
from pyrlang.dist_proto.base_dist_protocol import BaseDistProtocol

LOG = logging.getLogger(__name__)


class DistServerProtocol(BaseDistProtocol):
    """Protocol handles incoming connections from other nodes."""

    def __init__(self, node_name: str) -> None:
        super().__init__(node_name=node_name)

        self.alive_peer_ = ""
        """ Name of the peer that was told 'alive' and has not answered. """

    def connection_lost(self, exc: Optional[Exception]) -> None:
        """The connection ended; its peer, if the handshake was over, is down."""
        super().connection_lost(exc)
        self.state_ = self.DISCONNECTED

    def on_packet(self, data: bytes) -> bytes:
        """Handle incoming dist_proto packet

        :param data: The packet after the header had been removed
        """
        if self.state_ == self.CONNECTED:  # this goes first for perf reasons
            return self.on_packet_connected(data)

        elif self.state_ == self.RECV_NAME:
            return self.on_packet_recvname(data)

        elif self.state_ == self.WAIT_ALIVE_REPLY:
            return self.on_packet_alive_reply(data)

        # The only state left: destroy() stops packets for a closed connection.
        return self.on_packet_challengereply(data)

    def _send_status(self, status: str) -> None:
        self._send_packet2(handshake.encode_status(handshake.Status(status)))

    def on_packet_recvname(self, data: bytes) -> bytes:
        """Handle RECV_NAME command, the first packet in a new connection:
        check the peer's flags and answer with a status, as
        ``dist_util:handshake_other_started`` does."""
        msg = handshake.decode_name(data)
        LOG.info("RECV_NAME: %s (creation %d)", msg.name, msg.creation)

        self.peer_flags_ = flags.expand_mandatory_25(msg.flags)
        missing = flags.missing_mandatory(self.peer_flags_)
        if missing:
            self._send_status("not_allowed")
            return self.raise_protocol_error(
                "Connection attempt from node %s rejected since it cannot "
                "handle %s" % (msg.name, missing)
            )

        node = self.get_node()
        if msg.name in node.dist_nodes_:
            # Already connected to that node. It decides: 'true' if it lost
            # the old connection without us noticing, else 'false'.
            self.alive_peer_ = msg.name
            self._send_status("alive")
            self.state_ = self.WAIT_ALIVE_REPLY
            return b""

        status = node.dist_.accept_pending(msg.name)
        self._send_status(status)
        if status == "nok":
            # Simultaneous connect: our own connection to the peer goes on.
            LOG.info("Status nok to %s: our connection to it wins", msg.name)
            self.destroy()
            return b""

        self.peer_name_ = msg.name
        self._start_challenge()
        return b""

    def _start_challenge(self) -> None:
        self.my_challenge_ = handshake.new_challenge()
        self._send_challenge(self.my_challenge_)
        self.state_ = self.WAIT_CHALLENGE_REPLY

    def on_packet_alive_reply(self, data: bytes) -> bytes:
        """The initiator's answer to status ``alive``
        (``dist_util:recv_status_reply``)."""
        status = handshake.decode_status(data).status
        if status == "true":
            # Go on; the old connection is closed once the cookie is checked.
            self.peer_name_ = self.alive_peer_
            self._start_challenge()
            return b""
        if status == "false":
            LOG.info("%s keeps its old connection", self.alive_peer_)
            self.destroy()
            return b""
        return self.raise_protocol_error(
            "Handshake status %r where true or false is expected" % status
        )

    def on_packet_challengereply(self, data: bytes) -> bytes:
        """The initiator's answer to our challenge and its own challenge:
        check one, answer the other."""
        msg = handshake.decode_challenge_reply(data)

        if self.my_challenge_ is None:
            return self.raise_protocol_error(
                "In on_packet_challengereply: self.my_challenge_ is None [internal error]"
            )

        my_cookie = self.get_node().node_opts_.cookie_
        if not self.check_digest(
            digest=msg.digest, challenge=self.my_challenge_, cookie=my_cookie
        ):
            self.raise_protocol_error("Disallowed node connection (check the cookie)")

        self._send_challenge_ack(msg.challenge, my_cookie)
        self.packet_len_size_ = 4
        self.state_ = self.CONNECTED
        self.report_dist_connected()

        LOG.info("Incoming dist established from %s", self.peer_name_)
        return b""

    def _send_challenge(self, my_challenge: int) -> None:
        n = self.get_node()
        msg = handshake.Challenge(
            flags=n.node_opts_.dflags_,
            challenge=my_challenge,
            creation=n.dist_.creation_,
            name=self.node_name_,
        )
        self._send_packet2(handshake.encode_challenge(msg))

    def _send_challenge_ack(self, peers_challenge: int, cookie: str) -> None:
        """After cookie has been verified, send the confirmation by digesting
        our cookie with the remote challenge
        """
        digest = DistServerProtocol.make_digest(peers_challenge, cookie)
        ack = handshake.ChallengeAck(digest)
        self._send_packet2(handshake.encode_challenge_ack(ack))


__all__ = ["DistServerProtocol"]
