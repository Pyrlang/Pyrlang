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
import random
from typing import Optional

from pyrlang.dist_proto import handshake
from pyrlang.dist_proto.base_dist_protocol import BaseDistProtocol, DistributionError

LOG = logging.getLogger(__name__)


# LOG.setLevel(logging.INFO)


class DistServerProtocol(BaseDistProtocol):
    """Protocol handles incoming connections from other nodes."""

    def __init__(self, node_name: str) -> None:
        super().__init__(node_name=node_name)

    def connection_lost(self, exc: Optional[Exception]) -> None:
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

        elif self.state_ == self.WAIT_CHALLENGE_REPLY:
            return self.on_packet_challengereply(data)

        raise DistributionError("Unknown state for on_packet: %s" % self.state_)

    def on_packet_recvname(self, data: bytes) -> bytes:
        """Handle RECV_NAME command, the first packet in a new connection."""
        msg = handshake.decode_name(data)
        self.peer_flags_ = msg.flags
        self.peer_name_ = msg.name
        LOG.info("RECV_NAME: %s (creation %d)", msg.name, msg.creation)

        # Report
        self._send_packet2(handshake.encode_status(handshake.Status("ok")))

        self.my_challenge_ = int(random.random() * 0x7FFFFFFF)
        self._send_challenge(self.my_challenge_)

        self.state_ = self.WAIT_CHALLENGE_REPLY

        return b""

    def on_packet_challengereply(self, data: bytes) -> bytes:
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

        # TODO: start timer with node_opts_.network_tick_time_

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
