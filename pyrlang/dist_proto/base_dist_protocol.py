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

"""Base abstract Distribution connection class"""

import asyncio
import logging
import struct
from typing import TYPE_CHECKING, Any, NoReturn, Optional, Tuple, Union

from term import codec
from term.atom import Atom
from term.pid import Pid
from term.reference import Reference

from pyrlang import process
from pyrlang.dist_proto import control, dist_header, handshake
from pyrlang.dist_proto.flags import (
    DFLAG_ALIAS,
    DFLAG_ALTACT_SIG,
    DFLAG_DIST_HDR_ATOM_CACHE,
    DFLAG_EXIT_PAYLOAD,
    DFLAG_FRAGMENTS,
    DFLAG_SEND_SENDER,
)
from pyrlang.errors import DistributionError
from pyrlang.node_db import NodeDB

if TYPE_CHECKING:
    from pyrlang.node import Node

LOG = logging.getLogger(__name__)


# Distribution protocol delivers pairs of (control_term, message).
# http://erlang.org/doc/apps/erts/erl_dist_protocol.html
# First element of control term in a 'p' message defines what it is
def _decode_options() -> dict[str, Any]:
    """Options for decoding terms from the peer: bitstrings as ``BitString``,
    so that a bitstring sent back to Erlang stays a bitstring. A new dict per
    call, because ``codec.binary_to_term`` may add keys to it."""
    return {"bitstring": "BitString"}


# Marks a control message that has no payload; None would not do, it is a
# term (the atom undefined).
_NO_PAYLOAD: Any = object()

# Ticks per net tick time: the default of OTP's kernel parameter
# net_tickintensity.
TICK_INTENSITY = 4

CONTROL_TERM_LINK = 1
CONTROL_TERM_SEND = 2
CONTROL_TERM_EXIT = 3
CONTROL_TERM_UNLINK = 4  # obsolete since OTP 26, replaced by UNLINK_ID

CONTROL_TERM_NODE_LINK = 5  # Deprecated, can be later reused by BEAM VM

CONTROL_TERM_REG_SEND = 6
CONTROL_TERM_GROUP_LEADER = 7  # TODO
CONTROL_TERM_EXIT2 = 8

CONTROL_TERM_SEND_TT = 12  # TODO
CONTROL_TERM_EXIT_TT = 13  # TODO
CONTROL_TERM_REG_SEND_TT = 16  # TODO
CONTROL_TERM_EXIT2_TT = 18  # TODO

CONTROL_TERM_MONITOR_P = 19
CONTROL_TERM_DEMONITOR_P = 20
CONTROL_TERM_MONITOR_P_EXIT = 21

CONTROL_TERM_SEND_SENDER = 22
CONTROL_TERM_SEND_SENDER_TT = 23

# The link protocol of OTP 23.3, mandatory since OTP 26 (DFLAG_UNLINK_ID).
CONTROL_TERM_UNLINK_ID = 35
CONTROL_TERM_UNLINK_ID_ACK = 36


class BaseDistProtocol(asyncio.Protocol):
    """Defines Erlang distribution protocol (shared parts).
    Concrete implementations for incoming (DistServerProtocol) and outgoing
    (DistClientProtocol) are located in the corresponding modules.
    """

    #
    # Used by both Incoming and Outgoing protocols
    #
    DISCONNECTED = "disconn"
    CONNECTED = "conn"

    #
    # Used by Incoming protocol only
    #
    RECV_NAME = "recvname"
    # Status 'alive' was sent: the peer is already connected; its next message
    # is status 'true' (use this new connection) or 'false' (close it).
    WAIT_ALIVE_REPLY = "wait_alive_reply"
    WAIT_CHALLENGE_REPLY = "wait_ch_reply"

    #
    # Used by Outgoing protocol only
    #

    RECV_STATUS = "recv_status"
    RECV_CHALLENGE = "recv_challenge"
    RECV_CHALLENGE_ACK = "recv_challenge_ack"

    node_db = NodeDB()

    def __init__(self, node_name: str) -> None:
        """Create connection handler object."""
        super().__init__()

        self.node_name_ = node_name
        """ Name of the running Erlang node. """

        self.packet_len_size_ = 2
        """ Packet size header is variable, 2 bytes before handshake is finished
            and 4 bytes afterwards. """

        self.addr_: Optional[Tuple[str, int]] = None

        self.peer_flags_ = 0
        self.peer_name_: Optional[str] = None
        self.my_challenge_: Optional[int] = None

        self.state_ = self.DISCONNECTED
        """ FSM state for the protocol state-machine. """

        self.transport_: Optional[asyncio.Transport] = None
        self.unconsumed_data_ = bytearray()
        """ Received bytes that are not handled yet: not a whole packet, or
            reading is paused. """

        self.backlog_messages_ = 0
        self.backlog_bytes_ = 0
        """ Messages from this connection, and their bytes, that wait in
            process inboxes (the receive backlog). """

        self.max_backlog_messages_ = 1
        self.max_backlog_bytes_ = 1
        """ Reading pauses at these; set from the node when connected. """

        self.reading_paused_ = False
        """ Reading is paused because the backlog is full. """

        self.resume_scheduled_ = False

        self.held_: Optional[list[tuple[Any, ...]]] = None
        """ Signals held back while a spawned process starts. """

        self.writable_ = asyncio.Event()
        """ Set unless the transport asked us to stop writing
            (``pause_writing``): its buffer is over the busy limit. """
        self.writable_.set()

        self.tick_timer_: Optional[asyncio.TimerHandle] = None
        """ Fires every quarter of the net tick time while connected. """

        self.tick_interval_ = 0.0
        """ Seconds between two ticks: net_ticktime / TICK_INTENSITY. """

        self.received_since_tick_ = False
        self.sent_since_tick_ = False
        self.silent_ticks_ = 0
        """ Ticks in a row during which the peer sent nothing. """

        self.incoming_ = dist_header.Incoming(headers=False, fragments=False)
        """ The peer's atom cache and unfinished fragmented messages;
            replaced when the handshake has settled the flags. """

        self.send_headers_ = False
        """ Packets start with a distribution header instead of 'p'. """

        self.send_fragments_ = False
        """ Large payloads are sent in fragments. """

        self.sequence_counter_ = 0
        """ Sequence id of the last message sent (used if it is fragmented). """

    def destroy(self) -> None:
        """Close the connection; safe to call more than once."""
        self.state_ = self.DISCONNECTED
        self.unconsumed_data_ = bytearray()
        self.incoming_.clear()
        if self.tick_timer_ is not None:
            self.tick_timer_.cancel()
            self.tick_timer_ = None
        self.writable_.set()  # nobody waits for a closed connection
        if self.transport_ is not None:
            self.transport_.close()
            self.transport_ = None

    def pause_writing(self) -> None:
        """The transport's buffer is over the busy limit (callback)."""
        LOG.debug("Sending to %s is busy", self.peer_name_)
        self.writable_.clear()

    def resume_writing(self) -> None:
        """The transport's buffer is below its low-water mark (callback)."""
        LOG.debug("Sending to %s is no longer busy", self.peer_name_)
        self.writable_.set()

    async def wait_writable(self) -> None:
        """Wait while the transport's buffer is over the busy limit."""
        if not self.writable_.is_set():
            await self.writable_.wait()

    def backlog_add(self, nbytes: int) -> None:
        """A message from this connection was put into a process inbox."""
        self.backlog_messages_ += 1
        self.backlog_bytes_ += nbytes

    def backlog_release(self, nbytes: int) -> None:
        """A process took a message from this connection out of its inbox
        (or exited without taking it)."""
        self.backlog_messages_ -= 1
        self.backlog_bytes_ -= nbytes
        if self.reading_paused_ and not self.resume_scheduled_ and self._backlog_low():
            # Not from here: this runs inside a process's inbox read.
            self.resume_scheduled_ = True
            asyncio.get_running_loop().call_soon(self._resume_reading)

    def _backlog_full(self) -> bool:
        return (
            self.backlog_messages_ >= self.max_backlog_messages_
            or self.backlog_bytes_ >= self.max_backlog_bytes_
        )

    def _backlog_low(self) -> bool:
        return (
            self.backlog_messages_ <= self.max_backlog_messages_ // 2
            and self.backlog_bytes_ <= self.max_backlog_bytes_ // 2
        )

    def _pause_reading(self) -> None:
        """Stop reading until the backlog is down to half: the peer's
        sending processes are suspended when its buffer for us fills."""
        LOG.debug(
            "Receive backlog from %s is full (%d messages, %d bytes): pausing",
            self.peer_name_,
            self.backlog_messages_,
            self.backlog_bytes_,
        )
        self.reading_paused_ = True
        if self.transport_ is not None:
            self.transport_.pause_reading()

    def _resume_reading(self) -> None:
        self.resume_scheduled_ = False
        if not self.reading_paused_ or self.transport_ is None:
            return
        LOG.debug("Receive backlog from %s is down: resuming", self.peer_name_)
        self.reading_paused_ = False
        # The peer was not silent: we did not read.
        self.received_since_tick_ = True
        self._handle_buffer()  # what was read before the pause
        if not self.reading_paused_ and self.transport_ is not None:
            self.transport_.resume_reading()

    def connection_made(self, transport: asyncio.BaseTransport) -> None:
        """Connection has been accepted and established (callback)."""
        sock = transport.get_extra_info("socket")
        if isinstance(transport, asyncio.Transport):
            self.transport_ = transport
        else:
            self.transport_ = None
        self.addr_ = sock.getpeername()
        self.state_ = self.RECV_NAME

    def data_received(self, data: bytes) -> None:
        """Bytes from the peer: split them into packets and handle each. A
        malformed packet closes the connection."""
        self.received_since_tick_ = True
        self.unconsumed_data_ += data
        self._handle_buffer()

    def _handle_buffer(self) -> None:
        try:
            self._consume_packets()
        except DistributionError as e:
            # Bytes from the network are untrusted: a bad packet ends this
            # connection only (the error itself is logged where it is raised).
            LOG.error("Closing the connection with %s: %s", self.peer_name_, e)
            self._handshake_failed(e)
            self.destroy()

    def _handshake_failed(self, error: DistributionError) -> None:
        """The connection is being closed because of ``error``; overridden
        where someone waits for the handshake's outcome."""

    def _consume_packets(self) -> None:
        """Hand every whole packet in the buffer to ``on_packet``, until the
        receive backlog is full. The consumed bytes leave the buffer once, at
        the end: a read that holds many packets, or a large packet that
        arrives in many reads, is not copied again for each of them."""
        buf = self.unconsumed_data_
        pos = 0
        try:
            # The transport is gone if an earlier packet closed the connection.
            while self.transport_ is not None and not self.reading_paused_:
                # 2-byte packet lengths during the handshake, 4 afterwards.
                size_len = self.packet_len_size_
                if len(buf) - pos < size_len:
                    return
                fmt = ">H" if size_len == 2 else ">I"
                (pkt_size,) = struct.unpack_from(fmt, buf, pos)
                start = pos + size_len
                if len(buf) - start < pkt_size:
                    return  # the rest of the packet is still on its way
                with memoryview(buf) as view:
                    packet = bytes(view[start : start + pkt_size])
                pos = start + pkt_size
                self.on_packet(packet)
                if self._backlog_full():
                    self._pause_reading()
        finally:
            if self.unconsumed_data_ is buf:  # not replaced by destroy()
                del buf[:pos]

    def on_packet(self, data: bytes) -> bytes:
        """Handle one packet of the handshake.

        :return: False to close the connection"""
        raise NotImplementedError()

    def get_node(self) -> "Node":
        """Use this to get access to the Pyrlang node which owns this protocol.
        :rtype: pyrlang2.node.Node
        """
        return self.node_db.get(self.node_name_)

    def connection_lost(self, _exc: Optional[Exception]) -> None:
        """Handler is called when the client has disconnected"""
        self.destroy()

        if self.peer_name_ is not None:
            # self._inform_local_node(("node_disconnected", self.peer_name_))
            try:
                n = self.node_db.get(self.node_name_)
            except AttributeError:
                return  # the node was destroyed before its connections closed
            # A newer connection to the same peer may have replaced this one.
            if n.dist_nodes_.get(self.peer_name_) is self:
                n.unregister_dist_node(self.peer_name_)
                n.on_dist_node_down(self.peer_name_)

    def _inform_local_node(self, msg: Any) -> None:
        self.get_node().inbox_.put_nowait(msg)

    def _send_packet2(self, content: bytes) -> None:
        """Send a handshake-time status message with a 2 byte length prefix"""
        # Handshake packets carry challenges and digests: only sizes are logged.
        LOG.debug("out: handshake packet of %d bytes", len(content))
        msg = struct.pack(">H", len(content)) + content
        if self.transport_ is None:
            self.raise_protocol_error(
                "Transport is None in _send_packet2 [internal error]"
            )
        else:
            self.transport_.write(msg)

    def _send_packet4(self, content: bytes) -> None:
        """Send a connection-time status message with a 4 byte length prefix"""
        LOG.debug("out %d: %s", len(content), content)
        msg = struct.pack(">I", len(content)) + content
        if self.transport_ is None:
            self.raise_protocol_error(
                "Transport is None in _send_packet4 [internal error]"
            )
        self.sent_since_tick_ = True
        self.transport_.write(msg)

    def on_passthrough_message(self, control_term: Any, msg_term: Any) -> None:
        """Act on a control message that ``control.check_control`` accepted
        (so its number, arity and element types are right) and its message.
        Synchronous, so that the signals of a connection take effect in the
        order they arrived; signals for other nodes are queued, not waited
        for.
        """
        LOG.debug("Dist msg_t=%s; ctrl_t=%s", msg_term, control_term)

        control_term, msg_term = control.plain_form(control_term, msg_term)
        ctrl_msg_type = control_term[0]

        n = self.get_node()

        if ctrl_msg_type == CONTROL_TERM_REG_SEND:
            n.send_nowait(
                sender=control_term[1], receiver=control_term[3], message=msg_term
            )

        elif ctrl_msg_type == CONTROL_TERM_SEND:
            n.send_nowait(sender=None, receiver=control_term[2], message=msg_term)

        elif ctrl_msg_type == CONTROL_TERM_SEND_SENDER:
            n.send_nowait(
                sender=control_term[1], receiver=control_term[2], message=msg_term
            )

        elif ctrl_msg_type == control.SPAWN_REQUEST:
            _, req_id, parent, _group_leader, mfa, options = control_term
            # In OTP the reply is the new process's first signal: what it
            # sends to that node while it starts goes after the reply.
            self.held_ = []
            try:
                spawned = n.on_spawn_request(
                    req_id, parent, mfa[0], mfa[1], options, msg_term
                )
            finally:
                held, self.held_ = self.held_, None
            reply = (control.SPAWN_REPLY, req_id, parent, spawned.flags, spawned.result)
            self._control_message(reply)
            for m in held:
                self.send_command(m)
            if spawned.exited:
                # After the reply, like the signals of a process that lived.
                if spawned.flags & control.SPAWN_REPLY_FLAG_MONITOR:
                    self.send_command(
                        (
                            "monitor_p_exit",
                            spawned.result,
                            parent,
                            req_id,
                            spawned.reason,
                        )
                    )
                if spawned.flags & control.SPAWN_REPLY_FLAG_LINK:
                    self.send_command(("exit", spawned.result, parent, spawned.reason))

        elif ctrl_msg_type == control.ALIAS_SEND:
            _, from_pid, alias = control_term
            sender = from_pid if isinstance(from_pid, Pid) else None
            n.on_alias_send(sender, alias, msg_term)

        elif ctrl_msg_type == CONTROL_TERM_LINK:
            _, from_pid, to_pid = control_term
            n.on_link(from_pid, to_pid)

        elif ctrl_msg_type == CONTROL_TERM_UNLINK_ID:
            _, unlink_id, from_pid, to_pid = control_term
            # The ack goes out before anything else can be sent to from_pid.
            ack = (CONTROL_TERM_UNLINK_ID_ACK, unlink_id, to_pid, from_pid)
            self._control_message(ack)
            n.on_unlink_id(from_pid, to_pid)

        elif ctrl_msg_type == CONTROL_TERM_UNLINK_ID_ACK:
            _, unlink_id, from_pid, to_pid = control_term
            n.on_unlink_id_ack(unlink_id, from_pid, to_pid)

        elif ctrl_msg_type == CONTROL_TERM_UNLINK:
            # Not part of the protocol any more: a peer that was shown
            # DFLAG_UNLINK_ID must not send it.
            LOG.warning("Ignored obsolete UNLINK signal %s", control_term)

        elif ctrl_msg_type == CONTROL_TERM_MONITOR_P:
            _, sender, target, ref = control_term
            if n.where_is_process(target) is None:
                # No such process (or registered name): the monitor fires at
                # once with reason noproc, as on an Erlang node. Checked
                # first: Pyrlang's exceptions log an error when raised.
                n.send_monitor_exit(target, sender, ref, Atom("noproc"))
            else:
                n.monitor_process(origin_pid=sender, target=target, ref=ref)

        elif ctrl_msg_type == CONTROL_TERM_DEMONITOR_P:
            _, sender, target, ref = control_term
            # If the monitored process is gone, its monitors went with it.
            n.on_demonitor(origin_pid=sender, target=target, ref=ref)

        elif ctrl_msg_type == CONTROL_TERM_EXIT:
            # Exit signal due to a link
            _, from_pid, to_pid, reason = control_term
            if to_pid.is_local_to(n):
                n.on_link_exit(from_pid, to_pid, reason)

        elif ctrl_msg_type == CONTROL_TERM_EXIT2:
            # exit/2 called on the other node. As an alternate action
            # signal it may be addressed to an alias or a name.
            _, from_pid, to, reason = control_term
            to_pid = n.local_pid_of(to)
            if to_pid is not None:
                n.exit_process(from_pid, to_pid, reason)

        elif ctrl_msg_type == CONTROL_TERM_MONITOR_P_EXIT:
            _, from_pid, to_pid, ref, reason = control_term
            if to_pid.is_local_to(n):
                n.on_monitor_exit(from_pid, to_pid, ref, reason)

    def _start_ticking(self) -> None:
        """Start the tick timer of an established connection."""
        ticktime = self.get_node().node_opts_.network_tick_time_
        self.tick_interval_ = ticktime / TICK_INTENSITY
        self.received_since_tick_ = True
        self.sent_since_tick_ = False
        self.silent_ticks_ = 0
        self._schedule_tick()

    def _schedule_tick(self) -> None:
        self.tick_timer_ = asyncio.get_running_loop().call_later(
            self.tick_interval_, self._tick
        )

    def _tick(self) -> None:
        """Once per quarter of the net tick time, as ``dist_util``'s ticker:
        tell the peer we are alive if nothing else was sent, and give the
        peer up after four ticks in a row without a byte from it, which is
        1.0 to 1.25 tick times of silence."""
        if self.transport_ is None or self.transport_.is_closing():
            return
        if self.received_since_tick_ or self.reading_paused_:
            # While we do not read, the peer's silence is not its fault.
            self.silent_ticks_ = 0
        else:
            self.silent_ticks_ += 1
            if self.silent_ticks_ >= TICK_INTENSITY:
                LOG.error(
                    "Node %s not responding: closing the connection (net tick "
                    "time %s s)",
                    self.peer_name_,
                    self.tick_interval_ * TICK_INTENSITY,
                )
                self.destroy()
                return
        if not self.sent_since_tick_:
            self._send_packet4(b"")  # a tick
        self.received_since_tick_ = False
        self.sent_since_tick_ = False
        self._schedule_tick()

    def send_command(self, m: tuple[Any, ...]) -> None:
        """Send a signal to the peer now: ``("send", From, To, Msg)``,
        ``("link", From, To)``, ... (see ``_write_command``). Dropped if the
        connection is closing: the peer's processes see ``noconnection``."""
        if self.transport_ is None or self.transport_.is_closing():
            LOG.debug("Dropped %s to %s: connection closing", m[0], self.peer_name_)
            return
        if self.held_ is not None:
            self.held_.append(m)
            return
        self._write_command(m)

    def _write_command(self, m: tuple[Any, ...]) -> None:
        # Send a ('send', Dst, Msg) to deliver a message to the other side
        if m[0] == "send":
            _, from_pid, dst, msg = m
            ctrl = self._control_term_send(from_pid=from_pid, dst=dst)
            if ctrl is None:
                # As OTP: what the receiving node cannot handle is dropped.
                LOG.debug("%s has no aliases: message dropped", self.peer_name_)
                return None
            return self._control_message(ctrl, msg)

        elif m[0] == "monitor_p_exit":
            _, from_pid, to_pid, ref, reason = m
            if self.peer_flags_ & DFLAG_EXIT_PAYLOAD:
                ctrl = (control.PAYLOAD_MONITOR_P_EXIT, from_pid, to_pid, ref)
                return self._control_message(ctrl, reason)
            ctrl = (CONTROL_TERM_MONITOR_P_EXIT, from_pid, to_pid, ref, reason)
            return self._control_message(ctrl)

        elif m[0] == "monitor_p":
            _, src_pid, target_pid, ref = m
            ctrl = (CONTROL_TERM_MONITOR_P, src_pid, target_pid, ref)
            return self._control_message(ctrl)

        elif m[0] == "demonitor_p":
            _, src_pid, target_pid, ref = m
            ctrl = (CONTROL_TERM_DEMONITOR_P, src_pid, target_pid, ref)
            return self._control_message(ctrl)

        elif m[0] in ["exit", "exit2"]:
            _, from_pid, to_pid, reason = m
            LOG.info("Sending exit %s (node %s)", to_pid, to_pid.node_name_)
            if self.peer_flags_ & DFLAG_EXIT_PAYLOAD:
                # The reason goes as payload, where it may be large.
                number = (
                    control.PAYLOAD_EXIT if m[0] == "exit" else control.PAYLOAD_EXIT2
                )
                return self._control_message((number, from_pid, to_pid), reason)
            control_tag = CONTROL_TERM_EXIT if m[0] == "exit" else CONTROL_TERM_EXIT2
            ctrl = (control_tag, from_pid, to_pid, reason)
            return self._control_message(ctrl)

        elif m[0] == "link":
            _, pid1, pid2 = m
            ctrl = (CONTROL_TERM_LINK, pid1, pid2)
            LOG.info("Sending link %s <-> %s", pid1, pid2)
            return self._control_message(ctrl)

        elif m[0] == "unlink":
            _, unlink_id, from_pid, to_pid = m
            ctrl = (CONTROL_TERM_UNLINK_ID, unlink_id, from_pid, to_pid)
            LOG.info("Sending unlink %s -> %s", from_pid, to_pid)
            return self._control_message(ctrl)

        LOG.error("Unhandled message to InConnection %s", m)

    def _control_term_send(
        self, from_pid: Optional[Pid], dst: Union[Atom, Pid, Reference]
    ) -> Optional[tuple[Any, ...]]:
        """Creates a control term for dist protocol.

        :type from_pid: term.pid.Pid
        :type dst: term.atom.Atom or term.pid.Pid or term.reference.Reference
        :return: None if the peer cannot receive a message for ``dst``
        """
        if isinstance(dst, Atom):
            # REG_SEND must name a sender: OTP closes the connection over
            # {6, undefined, '', Name}.
            sender = from_pid
            if not isinstance(sender, Pid):
                sender = self.get_node().anonymous_pid()
            return CONTROL_TERM_REG_SEND, sender, Atom(""), dst
        if isinstance(dst, Reference):
            if self.peer_flags_ & DFLAG_ALTACT_SIG:
                # OTP 28+; ALIAS_SEND is to be removed in OTP 30.
                flags = control.ALTACT_SIG_FLG_ALIAS
                return control.ALTACT_SIG_SEND, flags, from_pid, dst
            if self.peer_flags_ & DFLAG_ALIAS:
                return control.ALIAS_SEND, from_pid, dst
            return None
        if isinstance(from_pid, Pid) and self.peer_flags_ & DFLAG_SEND_SENDER:
            # The peer understands SEND_SENDER, which tells it who sends.
            return CONTROL_TERM_SEND_SENDER, from_pid, dst
        return CONTROL_TERM_SEND, Atom(""), dst

    def _control_message(self, ctrl: tuple[Any, ...], msg: Any = _NO_PAYLOAD) -> None:
        """Pack a control message and, if given, its payload (a message or an
        exit reason; None is the atom ``undefined``, a payload like any other)
        and send them over the connection
        """
        payload = None if msg is _NO_PAYLOAD else codec.term_to_binary_2(msg)
        # All fragments of a message are written before anything else, so an
        # id that differs from the previous one identifies the sequence.
        self.sequence_counter_ = (self.sequence_counter_ + 1) & 0xFFFFFFFFFFFFFFFF
        for packet in dist_header.encode_packets(
            codec.term_to_binary_2(ctrl),
            payload,
            self.send_headers_,
            self.send_fragments_,
            self.sequence_counter_,
        ):
            self._send_packet4(packet)

    @staticmethod
    def make_digest(challenge: int, cookie: str) -> bytes:
        """The MD5 digest that answers ``challenge`` with ``cookie``."""
        return handshake.digest(challenge, cookie)

    def raise_protocol_error(self, msg: str) -> NoReturn:
        """Give up the connection because of what the peer sent.

        :raises DistributionError: always"""
        LOG.error("Error: %s (state %s)", msg, self.state_)
        raise DistributionError(msg=msg)

    @staticmethod
    def check_digest(digest: bytes, challenge: int, cookie: str) -> bool:
        """Hash cookie + the challenge together producing a verification hash
        and return if they match against the offered 'digest'.
        """
        return handshake.digest_matches(digest, challenge, cookie)

    def on_packet_connected(self, data: bytes) -> bytes:
        """Handle incoming dist packets in the connected state."""
        if data == b"":
            return b""  # this was a keepalive

        # A packet, or the fragments of one message put together, is one
        # control message and at most one message. Anything malformed raises
        # DistributionError, which closes this connection (see data_received).
        message = self.incoming_.packet(data)
        if message is None:
            return b""  # a fragment; its message is not complete yet
        atoms = message.atoms
        control_term, payload = control.split_message(
            message.data, atoms, _decode_options
        )
        if not control.check_control(control_term, payload is not None):
            LOG.warning(
                "Dropped %s from %s: not supported",
                control.NOT_HANDLED[control_term[0]],
                self.peer_name_,
            )
            return b""
        msg_term = None
        if payload is not None:
            msg_term = control.decode_payload(payload, atoms, _decode_options)

        # Messages that end up in process inboxes count towards this
        # connection's backlog until they are taken out.
        process.delivering(self, len(message.data))
        try:
            self.on_passthrough_message(control_term, msg_term)
        except Exception:  # a message handler of a user's process failed
            LOG.exception("Handling a control message from %s failed", self.peer_name_)
        finally:
            process.delivering(None)
        return b""

    def report_dist_connected(self) -> None:
        """The handshake is over: register the connection with the node and
        start ticking."""
        assert self.peer_name_ is not None
        LOG.info("Connected to %s", self.peer_name_)
        # self._inform_local_node(('node_connected', self.peer_name_, self))
        n = self.node_db.get(self.node_name_)
        # An older connection to the same peer ends here: the peer vouched
        # for the new one with the cookie (status 'alive' answered 'true').
        old = n.dist_nodes_.get(self.peer_name_)
        if old is not None and old is not self:
            LOG.info("Replacing the old connection to %s", self.peer_name_)
            old.destroy()
            n.on_dist_node_down(self.peer_name_)
        # What both nodes advertised decides the framing, as in OTP: with
        # either flag every packet has a distribution header.
        common = self.peer_flags_ & n.node_opts_.dflags_
        self.send_headers_ = bool(
            common & (DFLAG_DIST_HDR_ATOM_CACHE | DFLAG_FRAGMENTS)
        )
        self.send_fragments_ = bool(common & DFLAG_FRAGMENTS)
        self.incoming_ = dist_header.Incoming(
            headers=self.send_headers_,
            fragments=self.send_fragments_,
            max_fragmented_size=n.node_opts_.max_fragmented_size_,
        )
        opts = n.node_opts_
        self.max_backlog_messages_ = opts.recv_backlog_messages_
        self.max_backlog_bytes_ = opts.recv_backlog_bytes_
        if self.transport_ is not None:
            # pause_writing above the busy limit, resume_writing below 1/4.
            self.transport_.set_write_buffer_limits(high=opts.dist_buf_busy_limit_)
        n.register_dist_node(self.peer_name_, self)
        self._start_ticking()


__all__ = ["BaseDistProtocol"]
