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
import random

from pyrlang.dist_proto import handshake
from pyrlang.dist_proto.base_dist_protocol import BaseDistProtocol

LOG = logging.getLogger(__name__)
LOG.setLevel(logging.INFO)


class DistClientProtocol(BaseDistProtocol):
    """Handles outgoing connections from our to other nodes."""

    def __init__(self, node_name: str) -> None:
        super().__init__(node_name=node_name)

    def connection_made(self, transport: asyncio.BaseTransport) -> None:
        super().connection_made(transport)
        self._send_name()
        self.state_ = self.RECV_STATUS

    def on_packet(self, data: bytes) -> bytes:
        """Handle incoming dist_proto packet

        :param data: The packet after the header had been removed
        """

        if self.state_ == self.CONNECTED:
            return self.on_packet_connected(data)

        if self.state_ == self.RECV_STATUS:
            return self.on_packet_recvstatus(data)

        elif self.state_ == self.RECV_CHALLENGE:
            return self.on_packet_recvchallenge(data)

        elif self.state_ == self.RECV_CHALLENGE_ACK:
            return self.on_packet_recvchallenge_ack(data)

        elif self.state_ == self.ALIVE:
            return self.on_packet_alive(data)

        return self.raise_protocol_error(
            "Unknown state for on_packet: %s" % self.state_
        )

    def _send_name(self) -> None:
        """Create and send first welcome packet."""
        n = self.get_node()
        msg = handshake.Name(
            flags=n.node_opts_.dflags_,
            creation=n.dist_.creation_,
            name=self.node_name_,
        )
        LOG.info("send_name %s", msg)
        self._send_packet2(handshake.encode_name(msg))

    def on_packet_recvstatus(self, data: bytes) -> bytes:
        status = handshake.decode_status(data).status

        # a duplicate connection detected
        if status == "alive":
            self.state_ = self.ALIVE
            return b""

        if status in ("ok", "ok_simultaneous"):
            self.state_ = self.RECV_CHALLENGE
            return b""

        return self.raise_protocol_error("Handshake bad status: %s" % status)

    def on_packet_alive(self, data: bytes) -> bytes:
        if data.startswith(b"true"):
            self.state_ = self.CONNECTED  # not sure if we have to challenge
            return data[4:]

        return self.raise_protocol_error("Duplicate connection denied")

    def on_packet_recvchallenge(self, data: bytes) -> bytes:
        msg = handshake.decode_challenge(data)
        self.peer_flags_ = msg.flags
        self.peer_name_ = msg.name

        self._send_challenge_reply(msg.challenge)

        self.state_ = self.RECV_CHALLENGE_ACK
        return b""

    def _send_challenge_reply(self, challenge: int) -> None:
        digest = self.make_digest(challenge, self.get_node().get_cookie())
        self.my_challenge_ = int(random.random() * 0x7FFFFFFF)

        reply = handshake.ChallengeReply(challenge=self.my_challenge_, digest=digest)
        return self._send_packet2(handshake.encode_challenge_reply(reply))

    def on_packet_recvchallenge_ack(self, data: bytes) -> bytes:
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

        self.packet_len_size_ = 4
        self.state_ = self.CONNECTED
        self.report_dist_connected()

        # TODO: start timer with node_opts_.network_tick_time_

        LOG.info("Outgoing dist connection: established with %s", self.peer_name_)
        return b""
