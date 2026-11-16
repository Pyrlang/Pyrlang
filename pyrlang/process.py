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
"""Python processes with a pid, an inbox, links and monitors."""

import asyncio
import collections
import logging
from typing import Any, Callable, Dict, Optional, Protocol, Set, cast

from term.atom import Atom
from term.pid import Pid
from term.reference import Reference

import pyrlang
from pyrlang import errors, pattern_match
from pyrlang.node_db import NodeDB
from pyrlang.pattern_match import Match

LOG = logging.getLogger(__name__)


class BacklogOwner(Protocol):
    """A connection that counts the messages it delivered into inboxes and that
    no process has taken out yet (its receive backlog, for flow control).
    """

    def backlog_add(self, nbytes: int) -> None:
        """A message of ``nbytes`` went into an inbox."""
        ...

    def backlog_release(self, nbytes: int) -> None:
        """A message of ``nbytes`` was taken out of an inbox."""
        ...


_claim: Optional[tuple[BacklogOwner, int]] = None
""" The connection whose message is being delivered right now, and the
    message's size. Every message put into an ``_Inbox`` meanwhile counts
    towards that connection's backlog. Deliveries are synchronous, so the
    connection sets this around each one (``delivering``). """


def delivering(owner: Optional[BacklogOwner], nbytes: int = 0) -> None:
    """Make messages put into inboxes from now on count towards the backlog
    of ``owner`` (None: towards no connection)."""
    global _claim
    _claim = None if owner is None else (owner, nbytes)


# A process inbox that remembers which messages came from a connection, and
# tells the connection when a process takes one out.
class _Inbox(asyncio.Queue[Any]):
    _claims: "collections.deque[Optional[tuple[BacklogOwner, int]]]"

    def _init(self, maxsize: int) -> None:
        super()._init(maxsize)
        self._claims = collections.deque()

    def _put(self, item: Any) -> None:
        super()._put(item)
        claim = _claim
        self._claims.append(claim)
        if claim is not None:
            claim[0].backlog_add(claim[1])

    def _get(self) -> Any:
        item = super()._get()
        claim = self._claims.popleft()
        if claim is not None:
            claim[0].backlog_release(claim[1])
        return item

    def release_claims(self) -> None:
        """The messages still inside no longer hold their connections back
        (the process is gone and will never take them)."""
        claims, self._claims = self._claims, collections.deque()
        for claim in claims:
            if claim is not None:
                claim[0].backlog_release(claim[1])
            self._claims.append(None)


class Process:
    """Implements Erlang process semantic and lifetime.
    Registers itself in the process registry, can receive and send messages.
    To optionally register self with a name, call
    ``node.register_name(self, term.Atom('fgsfds'))``

    Subclass it and handle incoming messages in
    ``handle_one_inbox_message(self, msg)``.

    .. note::
        Only a ``Process`` can serve as a target for sending messages, for
        linking and monitoring. You do not need to create a Process for simple
        one-way interactions with remote Erlang nodes.
    """

    node_db = NodeDB()
    # if we want receive to always match and route in a specific way,
    # we can put it here (should be list of `pyrlang.match.Match` object
    _match: Optional[Match] = None

    def __init__(self, passive: bool = False) -> None:
        """Create a process and register it with the active node, which
        gives it its pid.

        :param passive: False (default): the process has an inbox and a task
            that calls ``handle_one_inbox_message`` for every message.
            True: no inbox and no task; ``handle_message_from`` is called
            directly when a message arrives.
        """
        self.state = "init"
        self.passive_: bool = passive
        """ Having ``passive=True`` will only wake up this
            ``Process`` when a message arrives, to handle it, otherwise it will
            not get any CPU time for any empty polling loops. Having
            ``passive=False`` will run
            :py:meth:`~pyrlang.process.Process.process_loop`
            polling inbox.
        """

        node_obj = self.node_db.get()

        self.node_name_: str = node_obj.node_name_
        """ Convenience field to see the Node  """

        self.inbox_: asyncio.Queue[Any] = _Inbox()
        """ Message queue. Messages are detected by the ``_run``
            loop and handled one by one in ``handle_one_inbox_message()``.
            Messages from another node that wait here hold back reading from
            that node's connection once there are too many (see ``Node``).
        """

        self.inbox_rejects_: asyncio.Queue[Any] = asyncio.Queue()
        """ Used for selective receives. Stores messages which did not match while the rest of the
            inbox is scanned.
        """

        self.pid_ = node_obj.register_new_process(self)
        """ Process identifier for this object. Remember that when creating a 
            process, it registers itself in the node, and this creates a
            reference. 
            References prevent an object from being garbage collected.
            To destroy a process, get rid of this extra reference by calling
            ``exit()`` and telling it the cause of its death.
        """

        self.is_exiting_ = False

        self._monitored_by: Dict[Reference, Pid] = dict()
        """ Who monitors us. Either local or remote processes. """

        self._monitors: Dict[Reference, Pid] = dict()
        """ Who we monitor. NOTE: For simplicity multiple monitors of same 
            target are not implemented. """

        self._links: Dict[Pid, Optional[int]] = dict()
        """ Process local information about links, as the link protocol of
            erl_dist_protocol defines it: linked pid -> None if the link is
            active, or the id of our unlink that the other side has not
            acknowledged yet (the link is then inactive). """

        self._aliases: Set[Reference] = set()
        """ Active aliases of this process; removed when it exits. """

        self._signals: asyncio.Queue[tuple[str, Any]] = asyncio.Queue()
        """ Exit (and maybe later other) signals are placed here and handled
            at safe moments of time between handling messages. """

        if not self._match:
            self._match = Match()
        LOG.debug("Spawned process %s", self.pid_)

        if not self.passive_:
            event_loop = asyncio.get_running_loop()
            event_loop.create_task(self.process_loop())
            event_loop.create_task(self.handle_signals())

    def __etf__(self) -> Pid:
        """allow process objects to be put into messages to erlang"""
        return self.pid_

    async def process_loop(self) -> None:
        """Polls inbox in an endless loop.

        .. note::
            This will not be executed if the process was constructed with
            ``passive=True`` (the default). Passive processes should read
            their inbox directly from ``self.inbox_``.
        """
        while not self.is_exiting_:
            # If any messages have been handled recently, do not sleep
            # Else if no messages, sleep for some short time
            msg = await self.receive()
            if msg:
                self.handle_one_inbox_message(msg)

        LOG.debug("Process %s process_loop stopped", self.pid_)

    async def receive(
        self,
        match: Optional[Match] = None,
        timeout: Optional[float] = None,
        timeout_callback: Optional[Callable[[], Any]] = None,
    ) -> Any:
        """The next message that matches, as Erlang's selective ``receive``;
        messages that do not match stay in the inbox.

        :param match: the patterns to try; default: any message
        :param timeout: seconds to wait; None or 0 waits for ever
        :param timeout_callback: called on a timeout, and its result returned
        :raises pyrlang.errors.ProcessTimeoutError: on a timeout without a
            callback
        :return: what the handler of the matching pattern returns"""
        if not timeout:
            return await self._receive(match)

        # timeout functionality
        try:
            return await asyncio.wait_for(self._receive(match), timeout)
        except asyncio.TimeoutError:
            if not callable(timeout_callback):
                emsg = f"receive in {self} timed out"
                raise errors.ProcessTimeoutError(emsg)
            return timeout_callback()

    async def _receive(self, match: Optional[pattern_match.Match] = None) -> Any:
        LOG.debug("Starting receive")
        # if no override use default
        if not match:
            match = cast(Match, self._match)  # set in __init__

        if not self.inbox_rejects_.empty():
            raise ValueError("temporary inbox not empty")

        while True:
            msg = await self.inbox_.get()

            matched_pattern = match(msg)
            if matched_pattern:
                self._cleanup_inbox()
                return await matched_pattern.on_match_success(msg)

            self.inbox_rejects_.put_nowait(msg)
            self.inbox_.task_done()  # not sure we can say done this early

    def _cleanup_inbox(self) -> None:
        """Move data around between inbox and rejects inbox"""
        while not self.inbox_.empty():
            self.inbox_rejects_.put_nowait(self.inbox_.get_nowait())
            self.inbox_.task_done()
        while not self.inbox_rejects_.empty():
            self.inbox_.put_nowait(self.inbox_rejects_.get_nowait())
            self.inbox_rejects_.task_done()

    async def handle_signals(self) -> None:
        """Called from Node if the Node knows that there's a signal waiting
        to be handled."""
        # Signals defer exiting a process while doing something important
        while not self._signals.empty():
            _exit, reason = self._signals.get_nowait()
            if self.is_exiting_:
                continue  # a process exits once
            self._on_exit_signal(reason)

    def handle_inbox(self) -> int:
        """Do not override `handle_inbox`, instead go for
        `handle_one_inbox_message`
        :returns: How many messages have been handled
        """
        n_handled = 0
        try:
            while True:
                msg = self.inbox_.get_nowait()

                n_handled += 1
                self.handle_one_inbox_message(msg)
        except asyncio.QueueEmpty:
            return n_handled

    def handle_one_inbox_message(self, msg: Any) -> None:
        """Override this method to handle new incoming messages."""
        LOG.error("%s: Unhandled msg %s" % (self.pid_, msg))
        pass

    def handle_message_from(self, sender: Optional[Pid], msg: Any) -> None:
        """Override this instead of ``handle_one_inbox_message`` to also learn
        who sent the message: the sender's pid, or None if it is not known
        (a sender that gave none; a remote sender when the message came as
        SEND, which carries no sender). Called for ``passive`` processes
        only; a process with an inbox gets messages without their senders.
        """
        self.handle_one_inbox_message(msg)

    def deliver_message(self, msg: Any, sender: Optional[Pid] = None) -> None:
        """Places message into the inbox, or delivers it immediately to a
        handler (if process is ``passive``)."""
        if self.passive_:
            self.handle_message_from(sender, msg)
        else:
            self.inbox_.put_nowait(msg)

    def alias(self) -> Reference:
        """Create a process alias (EEP 53): a reference that can be used as
        a destination of ``Node.send`` here and of ``!`` on Erlang nodes,
        until :py:meth:`unalias` is called or the process exits. Useful as
        the reply address of a request: late replies to a removed alias are
        dropped instead of piling up in the inbox.
        """
        alias = self.get_node().create_alias(self.pid_)
        self._aliases.add(alias)
        return alias

    def unalias(self, alias: Reference) -> bool:
        """Deactivate an alias of this process.

        :return: True if it was an active alias of this process
        """
        if alias not in self._aliases:
            return False
        self._aliases.discard(alias)
        return self.get_node().remove_alias(alias)

    def links(self) -> Set[Pid]:
        """The processes this one is linked to (active links only)."""
        return {pid for pid, unlink_id in self._links.items() if unlink_id is None}

    def monitors(self) -> Dict[Reference, Pid]:
        """The monitors this process holds: reference -> monitored pid, as
        Erlang's ``process_info(P, monitors)``."""
        return dict(self._monitors)

    def monitored_by(self) -> Dict[Reference, Pid]:
        """The monitors on this process: reference -> monitoring pid, as
        Erlang's ``process_info(P, monitored_by)``."""
        return dict(self._monitored_by)

    def links_to_node(self, node_name: str) -> Set[Pid]:
        """Pids on ``node_name`` this process has link information about,
        active or being unlinked."""
        return {pid for pid in self._links if pid.node_name_ == node_name}

    def monitors_to_node(self, node_name: str) -> Dict[Reference, Pid]:
        """The monitors this process holds on processes of ``node_name``."""
        return {r: p for r, p in self._monitors.items() if p.node_name_ == node_name}

    def forget_monitors_from_node(self, node_name: str) -> None:
        """The connection to ``node_name`` is gone: the monitors its
        processes held on this one end without a message, as in OTP."""
        self._monitored_by = {
            r: p for r, p in self._monitored_by.items() if p.node_name_ != node_name
        }

    def add_link(self, pid: Pid) -> None:
        """Links pid to this process.
        Please use Node method :py:meth:`~pyrlang.node.Node.link` for proper
        linking.
        """
        self.link_sent(pid)

    def remove_link(self, pid: Pid) -> None:
        """Unlinks pid from this process at once, without the unlink protocol.
        Please use Node method :py:meth:`~pyrlang.node.Node.unlink` for
        proper unlinking.
        """
        self._links.pop(pid, None)

    # The six transitions of the link protocol and the exit signal. Used by
    # Node; the names follow "Link Protocol" in erl_dist_protocol.

    def link_sent(self, pid: Pid) -> bool:
        """This process links to ``pid``: the link becomes active and an
        outstanding unlink is forgotten.

        :return: True if a LINK signal has to be sent (the link was not active)
        """
        was_active = pid in self._links and self._links[pid] is None
        self._links[pid] = None
        return not was_active

    def link_received(self, pid: Pid) -> None:
        """A LINK signal from ``pid``: creates an active link, unless there
        is link information already (an unacknowledged unlink stays so)."""
        if pid not in self._links:
            self._links[pid] = None

    def unlink_sent(self, pid: Pid, unlink_id: int) -> bool:
        """This process unlinks ``pid``: the link becomes inactive until the
        other side acknowledges ``unlink_id``.

        :return: True if an UNLINK_ID signal has to be sent (the link was active)
        """
        if pid in self._links and self._links[pid] is None:
            self._links[pid] = unlink_id
            return True
        return False

    def unlink_received(self, pid: Pid) -> None:
        """An UNLINK_ID signal from ``pid``: an active link is removed; with
        an unlink of our own outstanding nothing changes."""
        if pid in self._links and self._links[pid] is None:
            del self._links[pid]

    def unlink_acked(self, pid: Pid, unlink_id: int) -> None:
        """An UNLINK_ID_ACK signal from ``pid``: ends our unlink if it is
        the one with ``unlink_id``."""
        if self._links.get(pid) == unlink_id and unlink_id is not None:
            del self._links[pid]

    def link_broken(self, pid: Pid) -> bool:
        """An exit signal due to the link with ``pid`` (it exited, or the
        connection to its node was lost): the link information is removed.

        :return: True if the link was active, so the signal has to be acted on
        """
        if pid not in self._links:
            return False
        return self._links.pop(pid) is None

    def exit(self, reason: Any = None) -> None:
        """Marks the object as exiting with the reason, informs links and
        monitors and unregisters the object from the node process
        dictionary.
        """
        self._signals.put_nowait(("exit", reason))
        self.get_node().signal_wake_up(self.pid_)

    def _on_exit_signal(self, reason: Any) -> None:
        """Internal function triggered between message handling."""
        if reason is None:
            reason = Atom("normal")

        self.is_exiting_ = True
        if isinstance(self.inbox_, _Inbox):
            self.inbox_.release_claims()
        self._release_monitors()
        self._trigger_monitors(reason)
        self._trigger_links(reason)

        n = self.node_db.get(self.node_name_)
        for alias in self._aliases:
            n.remove_alias(alias)
        self._aliases.clear()
        n.on_exit_process(self.pid_, reason)

    def get_node(self) -> "pyrlang.Node":
        """The node this process belongs to."""
        return self.node_db.get(self.node_name_)

    def _release_monitors(self) -> None:
        """On process exit the monitors this process holds end, as in OTP:
        their targets forget them (another node is sent DEMONITOR_P)."""
        node = self.get_node()
        monitors, self._monitors = self._monitors, {}
        for ref, target in monitors.items():
            node.release_monitor(self.pid_, target, ref)

    def _trigger_monitors(self, reason: Any) -> None:
        """On process exit inform all monitor owners that monitor us about the
        exit reason.
        """
        node = self.get_node()
        monitored_by, self._monitored_by = self._monitored_by, {}
        for monitor_ref, monitor_owner in monitored_by.items():
            if monitor_owner.is_local_to(node):
                node.on_monitor_exit(self.pid_, monitor_owner, monitor_ref, reason)
            else:
                # The other node makes the DOWN message from MONITOR_P_EXIT
                # and ends its monitor; a plain message would do neither.
                node.send_monitor_exit(self.pid_, monitor_owner, monitor_ref, reason)

    def _trigger_links(self, reason: Any) -> None:
        """Send the exit signal to the linked processes ('normal' too: it
        ends the link on the other side). If Reason is 'kill' it will be
        converted to 'killed'.
        """
        if isinstance(reason, Atom) and reason == "kill":
            reason = Atom("killed")

        node = self.get_node()
        linked = self.links()
        self._links.clear()
        for link in linked:
            node.send_link_exit_notification(
                sender=self.pid_, receiver=link, reason=reason
            )

    def add_monitor(self, pid: Pid, ref: Reference) -> None:
        """Helper function. To monitor a process please use Node's
        :py:meth:`~pyrlang.node.Node.monitor_process`.
        """
        self._monitors[ref] = pid

    def add_monitored_by(self, pid: Pid, ref: Reference) -> None:
        """Helper function. To monitor a process please use Node's
        :py:meth:`~pyrlang.node.Node.monitor_process`.
        """
        self._monitored_by[ref] = pid

    def monitor_fired(self, ref: Reference) -> bool:
        """The monitor ``ref`` this process holds fired: it ends here.

        :return: True if it was active, so the 'DOWN' message is delivered
        """
        return self._monitors.pop(ref, None) is not None

    def remove_monitor(self, pid: Pid, ref: Reference) -> None:
        """Helper function. To demonitor a process please use Node's
        :py:meth:`~pyrlang.node.Node.demonitor_process`.
        """
        existing = self._monitors.get(ref, None)
        if existing == pid:
            del self._monitors[ref]

    def remove_monitored_by(self, pid: Pid, ref: Reference) -> None:
        """Helper function. To demonitor a process please use Node's
        :py:meth:`~pyrlang.node.Node.demonitor_process`.
        """
        existing = self._monitored_by.get(ref, None)
        if existing == pid:
            del self._monitored_by[ref]
