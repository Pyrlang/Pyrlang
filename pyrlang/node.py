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
import asyncio
import logging
import socket
from dataclasses import dataclass
from typing import Any, Callable, Coroutine, Dict, Optional, Set, Union

from term import Atom, Pid, Reference
from term.list import ImproperList

from pyrlang import rex
from pyrlang.dist_proto import DistributionFlags, ErlangDistribution, control
from pyrlang.dist_proto.base_dist_protocol import BaseDistProtocol
from pyrlang.errors import (
    BadArgError,
    NodeException,
    ProcessNotFoundError,
    PyrlangException,
)
from pyrlang.net_kernel import NetKernel
from pyrlang.node_db import NodeDB
from pyrlang.process import Process
from pyrlang.rex import Rex

LOG = logging.getLogger(__name__)

# A pid, a registered name, a process alias, or a (node name, pid or name)
# pair.
_Receiver = Union[Pid, Atom, Reference, tuple[Any, Any]]


# What a node is called before another node gave it its dynamic name, as
# node() in OTP.
_NO_NAME = "nonode@nohost"

# Exit reason of a link to a process that does not exist.
_NOPROC = Atom("noproc")

# Unlink ids are 64-bit and never 0.
_MAX_UNLINK_ID = (1 << 64) - 1


# What became of a spawn request: the content of the SPAWN_REPLY and, for a
# process that was over before the reply, the exit reason for its link and
# monitor.
@dataclass(frozen=True)
class SpawnResult:
    result: Union[Pid, Atom]  # the new pid, or why there is none
    flags: int = 0  # control.SPAWN_REPLY_FLAG_* that were set up
    exited: bool = False
    reason: Any = None  # exit reason if exited


# Signals to a node whose connection is being set up, in the order they were
# sent; OTP queues them behind the pending connection the same way. They go
# out first when the connection is up, and are dropped if the setup fails.
class _PendingConnection:
    def __init__(self, loop: asyncio.AbstractEventLoop) -> None:
        self.queue_: list[tuple[Any, ...]] = []
        self.done_: asyncio.Future[None] = loop.create_future()
        """ Result: the queue has been handed to the connection; exception:
            the setup failed. """


# Where a signal went: the remote node, and the setup of its connection if it
# had to wait for one (None: queued on an established connection).
_Queued = tuple[str, Optional["asyncio.Future[None]"]]


class Node:
    """Implements an Erlang node which has a network name, a dictionary of
    processes and registers itself via EPMD.
    Node handles the networking asynchronously.

    This is the root object of an Erlang node, it must be created first and
    must outlive all other objects it manages, for them to be accessible
    over the network.

    Example:

    1. Create an async engine adapter:
        e = GeventEngine()  # located in `import Pyrlang`

    2. Create a node class with a name and a cookie
        ``node = Pyrlang.Node("py@127.0.0.1", "COOKIE", engine=e)``

    3. Start it via the engine adapter ``e.start(node)``

    4. Now anything that you do (for example an infinite loop with
        ``e.sleep(1)`` in it, will give CPU time to the node.
    """

    node_db = NodeDB()
    """ All existing local Node objects indexed by node_name: str """

    def __init__(
        self,
        node_name: Optional[str],
        cookie: str,
        hidden: bool = False,
        net_ticktime: float = 60,
        max_fragmented_size: int = 256 * 1024 * 1024,
        epmd: bool = True,
        dist_port: int = 0,
        host: Optional[str] = None,
        dist_buf_busy_limit: int = 1024 * 1024,
        recv_backlog_messages: int = 10_000,
        recv_backlog_bytes: int = 32 * 1024 * 1024,
    ) -> None:
        """Sets up the new node, initiating EPMD connection as necessary
        :param node_name: ``name@host``, or None for a dynamic node name
            (``erl -name undefined``): the first node this one connects to
            gives it a name on ``host``. Until then the node is
            ``nonode@nohost`` and cannot have processes; it is always
            hidden, does not listen and is not registered in EPMD
        :param cookie: str
        :param hidden: bool - set to True if you want node to be hidden
            (i.e. not visible in remote ``nodes().``, only in
            ``nodes(hidden)``; EPMD lists it as a hidden node)
        :param net_ticktime: seconds, as OTP's kernel parameter of that name
            (default 60 there too): an idle connection is ticked every quarter
            of it, and a node silent for that long is considered down. Use
            the value the Erlang nodes use.
        :param max_fragmented_size: bytes; large messages arrive in
            fragments, and a peer whose unfinished messages on one connection
            exceed this many bytes is disconnected (default 256 MiB)
        :param epmd: False starts the node without EPMD: it does not
            register, and other nodes are reached with :py:meth:`connect`
        :param dist_port: the port other nodes connect to; default 0 picks a
            free one. Give a fixed port when the node runs without EPMD
        :param host: for a dynamic node name: the host part the name will
            have, as other nodes know this host; default the host name of
            the machine
        :param dist_buf_busy_limit: bytes, as OTP's ``+zdbbl`` (default
            1 MiB there too): when more than this waits to be sent on a
            connection, :py:meth:`send` and the other awaitable signals to
            that node wait until the peer has read some of it. The
            ``*_nowait`` methods never wait: their data stays in memory
        :param recv_backlog_messages: messages; with ``recv_backlog_bytes``
            (bytes) the receive backlog of one connection: what it has put
            into process inboxes and the processes have not taken out yet.
            Reading from the connection pauses when either limit is reached
            and resumes when both are below half, so the peer's sending
            processes are suspended (OTP: ``busy_dist_port``) instead of
            this node running out of memory. One process that does not keep
            up holds back every message from that node, to all processes;
            messages to passive processes are handled at once and count
            for nothing. Defaults 10 000 messages, 32 MiB
        """
        if not net_ticktime > 0:
            raise BadArgError("net_ticktime must be positive")
        if not max_fragmented_size > 0:
            raise BadArgError("max_fragmented_size must be positive")
        if not dist_buf_busy_limit > 0:
            raise BadArgError("dist_buf_busy_limit must be positive")
        if not (recv_backlog_messages > 0 and recv_backlog_bytes > 0):
            raise BadArgError("recv_backlog_messages and _bytes must be positive")
        dynamic_host = None
        if node_name is None:
            dynamic_host = host or socket.gethostname()
            node_name = _NO_NAME
            hidden = True
        self.node_name_: str = node_name
        """ Node name as seen on the network. Use full node names here:
            ``name@hostname`` """

        self.node_db.register(self)

        self._tasks: Set[asyncio.Task[None]] = set()
        """ Tasks the node started (sends, signals): kept until done, so
            that none is garbage-collected while it runs. """

        self.inbox_: asyncio.Queue[Any] = asyncio.Queue()
        """ Contains Pyrlang's own messages to the local node. """

        self.pid_counter_ = 0

        self.unlink_counter_ = 0
        """ The last unlink id used: ids are 1..2^64-1 and unique among the
            unacknowledged UNLINK_ID signals of this node. """
        """ An internal counter used to generate unique process ids """

        self.processes_: Dict[Pid, Process] = {}
        """ Process dictionary which stores all the existing ``Process`` objects
            adressable by a pid.
    
            .. note:: This creates a python reference to an
                object preventing its automatic garbage collection.
                In the end of its lifetime an object must be explicitly removed
                from this dictionary using ``Process.exit`` method on the
                process.
        """

        self.reg_names_: Dict[Atom, Pid] = {}
        """ Registered objects dictionary, which maps atoms to pids
        """

        self.spawnables_: Dict[tuple[str, str], Callable[..., Process]] = {}
        """ What other nodes may spawn: (module, function) -> factory. """

        self.aliases_: Dict[Reference, Pid] = {}
        """ Active process aliases (EEP 53) of this node's processes. """

        self.is_exiting_ = False

        self._anonymous_pid: Optional[Pid] = None

        self.node_opts_ = DistributionFlags(
            cookie=cookie,
            net_ticktime=net_ticktime,
            max_fragmented_size=max_fragmented_size,
            dist_buf_busy_limit=dist_buf_busy_limit,
            recv_backlog_messages=recv_backlog_messages,
            recv_backlog_bytes=recv_backlog_bytes,
        )
        """ Distribution options object with feature support flags packed into 
            an integer. The remote node will receive these flags to know what
            features we can support.
        """
        if not hidden:
            self.node_opts_.set_node_published()

        self._signal_wakeups: Set[Pid] = set()

        self.dist_nodes_: Dict[str, BaseDistProtocol] = {}
        """ Established connections by peer node name. """

        self._dist_waiters: Dict[str, list[asyncio.Future[None]]] = {}
        """ Who waits for a connection to a peer to be established. """

        self._dist_pending: Dict[str, _PendingConnection] = {}
        """ Signals to nodes this node is connecting to, by peer name. """

        self.dist_ = ErlangDistribution(
            node_name=node_name,
            hidden=hidden,
            use_epmd=epmd,
            dist_port=dist_port,
            dynamic_host=dynamic_host,
        )

        self.rex_: Optional[Rex] = None
        self.net_kernel_: Optional[NetKernel] = None
        if dynamic_host is None:
            self._start_system_processes()

        # A Node lives in a running loop: get_event_loop() raises without one
        # since Python 3.14, and the node's tasks must run in the caller's loop.
        self._event_loop = asyncio.get_running_loop()
        # Done when the node listens and is registered; holds the error if
        # that failed.
        self._started: asyncio.Future[None] = self._event_loop.create_future()
        self._loop_task = self._event_loop.create_task(self._async_loop())
        # future object we're awaiting when running the loop for the node
        self.__completed_future = self._event_loop.create_future()

    def _start_system_processes(self) -> None:
        # Spawn and register (automatically) the process 'rex' for remote
        # execution, which takes 'rpc:call's from Erlang
        self.rex_ = Rex()

        # Spawn and register (automatically) the 'net_kernel' process which
        # handles special ping messages
        self.net_kernel_ = NetKernel()

    def adopt_name(self, node_name: str, creation: int) -> None:
        """Give a node that was created without a name the name and creation
        another node chose for it (the handshake status ``named:``). From
        now on the node can have processes; ``rex`` and ``net_kernel``
        start here.
        """
        if not self.dist_.name_pending_:
            raise NodeException("Node %s has a name already" % self.node_name_)
        self.node_db.remove(self)
        self.node_name_ = node_name
        self.dist_.node_name_ = node_name
        self.dist_.creation_ = creation
        self.dist_.name_pending_ = False
        self.node_db.register(self)
        LOG.info("This node is now %s (creation %d)", node_name, creation)
        self._start_system_processes()

    async def _async_loop(self) -> None:
        try:
            await self.dist_.start_distribution()
        except (PyrlangException, OSError) as e:
            LOG.error("Node %s could not start: %s", self.node_name_, e)
            if not self._started.done():
                self._started.set_exception(e)
                self._started.exception()  # seen, whether or not someone waits
            return
        if not self._started.done():
            self._started.set_result(None)

    async def wait_started(self) -> None:
        """Wait until the node accepts connections and is registered in
        EPMD (if it uses EPMD).

        :raises EPMDConnectionError: EPMD cannot be reached, or refused the
            node name
        :raises OSError: the node cannot listen on its port
        :raises NodeException: the node was destroyed before it started
        """
        await asyncio.shield(self._started)

    async def connect(self, node_name: str, host: str, port: int) -> None:
        """Connect to the node ``node_name`` that listens on ``host:port``,
        without asking EPMD (a node started with ``-erl_epmd_port`` or
        ``ERL_DIST_PORT``, or one whose port is known otherwise). Messages
        to that node then use this connection. Does nothing if the node is
        connected already.

        :raises DistributionError: the node cannot be reached or the
            handshake fails
        """
        if node_name not in self.dist_nodes_:
            await self.dist_.connect_to_node(
                local_node=self.node_name_,
                remote_node=node_name,
                address=(host, port),
            )

    async def handle_signals(self) -> None:
        while self._signal_wakeups:
            if self.is_exiting_:
                return  # destroy() has dropped the processes
            s_pid = self._signal_wakeups.pop()
            if s_pid not in self.processes_:
                LOG.info("got signal for untracked process %s", s_pid)
                continue
            await self.processes_[s_pid].handle_signals()

    def signal_wake_up(self, pid: Pid) -> None:
        self._signal_wakeups.add(pid)
        self._start_task(self.handle_signals())

    def on_exit_process(self, exiting_pid: Pid, reason: Any) -> None:
        LOG.info("Process %s exited with %s", exiting_pid, reason)
        del self.processes_[exiting_pid]

    def register_spawnable(
        self, module: str, function: str, factory: Callable[..., Process]
    ) -> None:
        """Let other nodes spawn a Python process: Erlang's
        ``spawn(Node, module, function, Args)`` (and ``spawn_link``,
        ``spawn_monitor``, ``spawn_opt``, ``spawn_request``) calls
        ``factory(*Args)``, which must return a new
        :py:class:`~pyrlang.process.Process`; its pid is what Erlang gets.
        The ``link`` and ``monitor`` options are honoured. If the factory
        raises, the spawned process counts as having exited with the
        exception as its reason.
        """
        self.spawnables_[(str(module), str(function))] = factory

    def on_spawn_request(
        self,
        req_id: Reference,
        parent: Pid,
        module: Atom,
        function: Atom,
        options: Any,
        args: Any,
    ) -> SpawnResult:
        """A SPAWN_REQUEST from ``parent`` on another node: start what is
        registered for ``module:function`` and set up the link and monitor
        the options ask for (``req_id`` is the monitor's reference).

        As on an Erlang node, a request that cannot run still gets a pid;
        that process is over at once: reason ``{undef, [{M, F, Args, []}]}``
        for an unknown function, ``badarg`` for an argument list that is
        not a list. ``erpc:execute_call/4`` and ``erpc:execute_cast/3``
        (what ``rpc:call``, ``erpc:call`` and their casts spawn) call a
        Python function like ``rex`` does.
        """
        wanted = control.spawn_options(options)
        if wanted is None:
            return SpawnResult(Atom("badopt"))
        link, monitor = wanted
        flags = (control.SPAWN_REPLY_FLAG_LINK if link else 0) | (
            control.SPAWN_REPLY_FLAG_MONITOR if monitor else 0
        )
        proc, reason = self._spawn(module, function, args)
        if proc is None:
            return SpawnResult(self.register_new_process(None), flags, True, reason)
        if monitor:
            proc.add_monitored_by(pid=parent, ref=req_id)
        if link:
            proc.link_received(parent)
        return SpawnResult(proc.pid_, flags)

    def _spawn(
        self, module: Atom, function: Atom, args: Any
    ) -> tuple[Optional[Process], Any]:
        """The process started for ``module:function(args...)``, or None and
        the reason the process that could not be started "exits" with."""
        if isinstance(args, str) and not isinstance(args, Atom):
            args = [ord(c) for c in args]  # a list of small integers
        if not isinstance(args, list) or isinstance(args, ImproperList):
            return None, Atom("badarg")
        factory = self.spawnables_.get((module, function))
        if factory is None:
            if module == "erpc" and function == "execute_call" and len(args) == 4:
                # Its exit reason is the reply (lib/kernel/src/erpc.erl).
                ref, mod, fun, call_args = args
                return None, (ref, Atom("return"), rex.apply(mod, fun, call_args))
            if module == "erpc" and function == "execute_cast" and len(args) == 3:
                rex.apply(*args)
                return None, Atom("normal")
            return None, (Atom("undef"), [(module, function, args, [])])
        try:
            proc = factory(*args)
        except Exception as e:  # a user hook: any failure is the exit reason
            LOG.exception("Spawning %s:%s failed", module, function)
            return None, e
        if not isinstance(proc, Process):
            return None, (Atom("bad_return_value"), Atom(type(proc).__name__))
        return proc, None

    def create_alias(self, pid: Pid) -> Reference:
        """A new alias for the local process ``pid``: a reference that
        :py:meth:`send` and other nodes accept as a destination. Use
        :py:meth:`pyrlang.process.Process.alias`, which also removes the
        alias when the process exits.
        """
        alias = Reference.create(
            node_name=self.node_name_, creation=self.dist_.creation_
        )
        self.aliases_[alias] = pid
        return alias

    def remove_alias(self, alias: Reference) -> bool:
        """Deactivate an alias: messages sent to it from now on are dropped.

        :return: True if the alias was active
        """
        return self.aliases_.pop(alias, None) is not None

    def register_new_process(self, proc: Optional[Process] = None) -> Pid:
        """Generate a new pid and add the process to the process dictionary.

        :type proc: Process or None
        :param proc: A new process which needs a pid, or None if you only
            need a fake pid
        :return: A new pid (does not modify the process in place, so please
            store the pid!)
        """
        if self.dist_.name_pending_:
            raise NodeException(
                "This node has no name yet (dynamic node name): connect to "
                "a node before creating processes"
            )
        # ID is the part that varies (the low 32 bits), Serial counts its
        # wrap-arounds, as in NEW_PID_EXT.
        pid1 = Pid(
            node_name=self.node_name_,
            id=self.pid_counter_ & 0xFFFFFFFF,
            serial=(self.pid_counter_ >> 32) & 0xFFFFFFFF,
            creation=self.dist_.creation_,
        )
        self.pid_counter_ += 1

        if proc is not None:
            self.processes_[pid1] = proc
        return pid1

    def anonymous_pid(self) -> Pid:
        """A pid of this node that belongs to no process: the sender of
        messages sent without one to a registered name on another node,
        where the protocol wants a pid."""
        if self._anonymous_pid is None:
            self._anonymous_pid = self.register_new_process(None)
        return self._anonymous_pid

    def register_name(self, proc: Process, name: Atom) -> None:
        """Add a name into registrations table (automatically removed when the
        referenced process is removed)

        :type proc: Process
        :param proc: The process to register
        :type name: Atom
        :param name: The name to register with
        """
        self.reg_names_[name] = proc.pid_

    def where_is_process(self, ident: Union[Atom, Pid]) -> Optional[Process]:
        """Look up a registered name or pid.

        :rtype: pyrlang.process.Process or None
        """
        if isinstance(ident, Atom) and ident in self.reg_names_:
            ident = self.reg_names_[ident]

        if isinstance(ident, Pid) and ident in self.processes_:
            return self.processes_[ident]

        return None

    def local_pid_of(self, dest: Union[Atom, Pid, Reference]) -> Optional[Pid]:
        """The pid on this node that ``dest`` stands for: a pid of this node
        itself, a registered name or an active alias. None for anything else.
        """
        if isinstance(dest, Pid):
            return dest if dest.is_local_to(self) else None
        if isinstance(dest, Atom):
            return self.reg_names_.get(dest)
        if isinstance(dest, Reference):
            return self.aliases_.get(dest)
        return None

    def where_is(self, ident: Union[Atom, Pid]) -> Pid:
        """Look up a registered name or pid.

        :param ident: an Atom or a Pid to convert to a Pid
        :type ident: term.atom.Atom or term.pid.Pid
        :rtype: term.pid.Pid
        """
        if isinstance(ident, Atom) and ident in self.reg_names_:
            return self.reg_names_[ident]

        if isinstance(ident, Pid):
            return ident

        raise BadArgError("where_is argument must be a pid or an atom (%s)" % ident)

    def send_nowait(
        self, sender: Optional[Pid], receiver: _Receiver, message: Any
    ) -> None:
        """Send a message from sync code, as :py:meth:`send` does, without
        waiting: a local process gets it at once, a message to another node
        is queued behind everything sent to that node before (also while
        the connection is being set up). Messages to a node that cannot be
        reached are dropped and logged."""
        self._route(sender, receiver, message)

    async def send(
        self, sender: Optional[Pid], receiver: _Receiver, message: Any
    ) -> None:
        """Deliver a message to a pid or to a registered name. The pid may be
        located on another Erlang node. Messages from one sender to one
        receiver arrive in the order sent, whether sent with this method or
        :py:meth:`send_nowait`.

        The message is delivered or queued before the first wait. Then this
        waits until the connection to the receiver's node is set up, and
        while more than ``dist_buf_busy_limit`` bytes wait to be sent on it.

        :raises NodeException: the receiver's node is not known to EPMD
        :raises EPMDConnectionError: the node's EPMD cannot be asked
        :raises DistributionError: the handshake with the node fails

        :param sender: Message sender
        :type sender: term.pid.Pid or None
        :type receiver: term.pid.Pid or term.atom.Atom or
            term.reference.Reference or Tuple[Atom, Pid or Atom]
        :param receiver: Message receiver, a pid, or a name, or a process
            alias (a message to an alias that is not active is dropped
            silently; an alias on another node needs ``sender``), or a tuple
            with node name and a receiver on the remote node.
        :param message: Any value which will be placed into the receiver
            inbox. Pyrlang processes use tuples but that is not enforced
            for your own processes.
        """
        queued = self._route(sender, receiver, message)
        if queued is not None:
            await self._dist_wait(*queued)

    def _route(
        self, sender: Optional[Pid], receiver: _Receiver, message: Any
    ) -> Optional[_Queued]:
        """Deliver a message locally, or queue it for another node, without
        waiting for anything.

        :return: where it was queued, or None if it was delivered locally
        """
        if isinstance(receiver, tuple):
            r_node, r_name = receiver
            if r_node == self.node_name_:  # atom compare
                return self._route(sender, r_name, message)
            return self._queue_send(sender, str(r_node), r_name, message)

        elif isinstance(receiver, Pid):
            if receiver.is_local_to(self):
                self._send_local(receiver, message, sender)
                return None
            return self._queue_send(sender, receiver.node_name_, receiver, message)

        elif isinstance(receiver, Atom):
            self._send_local_registered(receiver, message, sender)
            return None

        elif isinstance(receiver, Reference):
            if receiver.node_name_ == self.node_name_:
                self.on_alias_send(sender, receiver, message)
                return None
            if sender is None:
                # The control messages for aliases carry the sender's pid.
                raise BadArgError("Sending to a remote alias needs a sender pid")
            return self._queue_send(sender, str(receiver.node_name_), receiver, message)

        raise NodeException("Don't know how to send to %s" % receiver)

    def _queue_send(
        self, sender: Optional[Pid], dst_node: str, receiver: Any, message: Any
    ) -> _Queued:
        m = ("send", sender, receiver, message)
        return dst_node, self._dist_enqueue(dst_node, m)

    def register_dist_node(self, addr: str, proto: BaseDistProtocol) -> None:
        """
        add the protocol to dist nodes so that we can use it
        :param addr:
        :param proto:
        :return:
        """
        self.dist_nodes_[addr] = proto
        pending = self._dist_pending.pop(addr, None)
        if pending is not None:
            # What was sent while connecting goes first, in order.
            for message in pending.queue_:
                proto.send_command(message)
            pending.queue_.clear()
            if not pending.done_.done():
                pending.done_.set_result(None)
        for waiter in self._dist_waiters.pop(addr, []):
            if not waiter.done():
                waiter.set_result(None)

    async def wait_dist_node(self, name: str, timeout: float) -> bool:
        """Wait until a connection to the node ``name`` is established.

        :return: False if there is none after ``timeout`` seconds
        """
        if name in self.dist_nodes_:
            return True
        waiter: asyncio.Future[None] = self._event_loop.create_future()
        self._dist_waiters.setdefault(name, []).append(waiter)
        try:
            await asyncio.wait_for(waiter, timeout)
            return True
        except TimeoutError:
            return False

    def unregister_dist_node(self, addr: str) -> None:
        """
        remove dist node (disconnected most likley)
        :param addr:
        :return:
        """
        if addr not in self.dist_nodes_:
            return

        self.dist_nodes_.pop(addr)

    def _send_local_registered(
        self, receiver: Atom, message: Any, sender: Optional[Pid] = None
    ) -> None:
        """Try find a named process by atom key, drop a message into its inbox_

        :param receiver: A name, atom, of the receiver process
        :param message: The message
        :param sender: Who sends it, if known
        """
        if not isinstance(receiver, Atom):
            raise NodeException("_send_local_registered receiver must be an " "atom")

        receiver_obj = self.where_is_process(receiver)
        if receiver_obj is not None:
            # Not the message itself: formatting a large term costs more than
            # delivering it, and str() of a big integer can raise.
            LOG.debug("Send local reg=%s receiver=%s", receiver, receiver_obj)
            receiver_obj.deliver_message(msg=message, sender=sender)
        else:
            LOG.warning("Send to unknown %s ignored", receiver)

    def _send_local(
        self, receiver: Pid, message: Any, sender: Optional[Pid] = None
    ) -> None:
        """Try find a process by pid and drop a message into its ``inbox_``.

        :param receiver:  Pid who will receive the message
        :param message:  The message
        :param sender: Who sends it, if known
        """
        if not isinstance(receiver, Pid):
            raise NodeException("send's receiver must be a pid")

        dst = self.where_is_process(receiver)
        if dst is not None:
            dst.deliver_message(msg=message, sender=sender)
        else:
            LOG.debug("Message to %s dropped: no such process", receiver)

    def on_alias_send(
        self, sender: Optional[Pid], alias: Reference, message: Any
    ) -> None:
        """A message for a process alias of this node, from a local sender
        or another node. Dropped if the alias is not active (removed, its
        process gone, or not one of this node's references).
        """
        pid = self.aliases_.get(alias)
        if pid is None:
            LOG.debug("Message to inactive alias %s dropped", alias)
            return
        self._send_local(pid, message, sender)

    def get_cookie(self) -> str:
        """Get string cookie value for this node.
        TODO: Cookie per connection?
        """
        return self.node_opts_.cookie_

    async def dist_command(self, receiver_node: str, message: tuple[Any, ...]) -> None:
        """Send a signal to another node: queue the tuple, crafted by the
        caller for the connection (``("send", From, To, Msg)``, ...), behind
        everything sent to that node before. Then wait as :py:meth:`send`
        does.

        :param receiver_node: Name of a remote node
        :param message: A crafted tuple with command name and some more
            values
        :raises NodeException: if the node is not known to EPMD
        :raises EPMDConnectionError: if the node's EPMD cannot be asked
        :raises DistributionError: if the handshake with the node fails
        """
        await self._dist_wait(receiver_node, self._dist_enqueue(receiver_node, message))

    def _dist_enqueue(
        self, receiver_node: str, message: tuple[Any, ...]
    ) -> Optional["asyncio.Future[None]"]:
        """Queue a signal for ``receiver_node`` behind everything queued for
        it before, starting a connection setup if there is no connection.
        Nothing here waits or raises.

        :return: None if the node is connected; else the setup's outcome,
            which raises if the setup fails (the signals are dropped then)
        """
        if self.is_exiting_:
            LOG.debug(
                "Dropped %s to %s: the node is exiting", message[0], receiver_node
            )
            return None
        conn = self.dist_nodes_.get(receiver_node)
        if conn is not None:
            conn.send_command(message)
            return None
        pending = self._dist_pending.get(receiver_node)
        if pending is None:
            pending = _PendingConnection(self._event_loop)
            self._dist_pending[receiver_node] = pending
            self._start_task(self._set_up_connection(receiver_node, pending))
        pending.queue_.append(message)
        return pending.done_

    async def _set_up_connection(self, name: str, pending: _PendingConnection) -> None:
        """Connect to ``name`` for the signals in ``pending``; the
        connection takes them over when it is registered."""
        LOG.info("Node %s is not connected: connecting", name)
        try:
            if not await self.dist_.connect_to_node(
                local_node=self.node_name_, remote_node=name
            ):
                raise NodeException("Node %s is not known to EPMD" % name)
        except (PyrlangException, OSError) as e:
            self._setup_failed(name, pending, e)

    def _setup_failed(
        self, name: str, pending: _PendingConnection, error: Exception
    ) -> None:
        """Drop the signals of a failed setup. As in OTP, links and monitors
        to processes of that node end with ``noconnection``."""
        if self._dist_pending.get(name) is not pending:
            return  # a connection from the peer took the signals over
        del self._dist_pending[name]
        LOG.info("Dropped %d signals to %s: %s", len(pending.queue_), name, error)
        pending.queue_.clear()
        if not pending.done_.done():
            pending.done_.set_exception(error)
            pending.done_.exception()  # seen, whether or not someone waits
        if name not in self.dist_nodes_:
            self.on_dist_node_down(name)

    async def _dist_wait(
        self, node: str, setup: Optional["asyncio.Future[None]"]
    ) -> None:
        """Wait for the connection to ``node`` to be set up, then while its
        send buffer is over ``dist_buf_busy_limit``."""
        if setup is not None:
            # Shielded: shared with everyone who sent while connecting.
            await asyncio.shield(setup)
        conn = self.dist_nodes_.get(node)
        if conn is not None:
            await conn.wait_writable()

    def link_nowait(self, pid1: Pid, pid2: Pid, local_only: bool = False) -> None:
        """:py:meth:`link` for sync code: the link is made, and the LINK
        signal queued behind what was sent before, when this returns;
        nothing waits for the connection."""
        self._link_now(pid1, pid2, local_only)

    async def link(self, pid1: Pid, pid2: Pid, local_only: bool = False) -> None:
        """Link two processes, at least one of them local. A local process
        gets the link at once; a remote one is sent a LINK signal, unless the
        local process already has an active link to it. Then this waits as
        :py:meth:`send` does.

        :param pid1: First pid
        :type pid1: term.pid.Pid
        :param pid2: Second pid
        :type pid2: term.pid.Pid
        :param local_only: If set to True, nothing is sent to a remote pid
        """
        for queued in self._link_now(pid1, pid2, local_only):
            await self._dist_wait(*queued)

    def _link_now(self, pid1: Pid, pid2: Pid, local_only: bool) -> list[_Queued]:
        queued = []
        for mine, other in ((pid1, pid2), (pid2, pid1)):
            if not mine.is_local_to(self):
                continue
            proc = self.processes_.get(mine)
            if proc is None:
                # Linking to a dead process: the other one gets exit 'noproc'
                q = self._link_exit(sender=mine, receiver=other, reason=_NOPROC)
                if q is not None:
                    queued.append(q)
            elif proc.link_sent(other):
                if not other.is_local_to(self) and not local_only:
                    node = other.node_name_
                    setup = self._dist_enqueue(node, ("link", mine, other))
                    queued.append((node, setup))
        return queued

    def unlink_nowait(self, pid1: Pid, pid2: Pid, local_only: bool = False) -> None:
        """:py:meth:`unlink` for sync code: nothing waits for the
        connection."""
        self._unlink_now(pid1, pid2, local_only)

    async def unlink(self, pid1: Pid, pid2: Pid, local_only: bool = False) -> None:
        """Unlink two processes, at least one of them local. Towards a
        remote process this starts the unlink protocol: UNLINK_ID is sent and
        the link is inactive from now on; the remote side acknowledges later.
        Then this waits as :py:meth:`send` does.

        :param pid1: First pid
        :type pid1: term.pid.Pid
        :param pid2: Second pid
        :type pid2: term.pid.Pid
        :param local_only: If set to True, nothing is sent to a remote pid
            and the link is dropped at once
        """
        for queued in self._unlink_now(pid1, pid2, local_only):
            await self._dist_wait(*queued)

    def _unlink_now(self, pid1: Pid, pid2: Pid, local_only: bool) -> list[_Queued]:
        queued = []
        for mine, other in ((pid1, pid2), (pid2, pid1)):
            if not mine.is_local_to(self):
                continue
            proc = self.processes_.get(mine)
            if proc is None:
                continue
            if other.is_local_to(self) or local_only:
                proc.remove_link(other)
                continue
            self.unlink_counter_ = self.unlink_counter_ % _MAX_UNLINK_ID + 1
            unlink_id = self.unlink_counter_
            if proc.unlink_sent(other, unlink_id):
                node = other.node_name_
                message = ("unlink", unlink_id, mine, other)
                queued.append((node, self._dist_enqueue(node, message)))
        return queued

    #
    # Link signals arriving from another node
    #

    def on_link(self, from_pid: Pid, to_pid: Pid) -> None:
        """A LINK signal: ``from_pid`` (remote) links to ``to_pid`` (local)."""
        proc = self.processes_.get(to_pid)
        if proc is None:
            self._link_exit(sender=to_pid, receiver=from_pid, reason=_NOPROC)
        else:
            proc.link_received(from_pid)

    def on_unlink_id(self, from_pid: Pid, to_pid: Pid) -> None:
        """An UNLINK_ID signal (the connection has sent the ack already)."""
        proc = self.processes_.get(to_pid)
        if proc is not None:
            proc.unlink_received(from_pid)

    def on_unlink_id_ack(self, unlink_id: int, from_pid: Pid, to_pid: Pid) -> None:
        """An UNLINK_ID_ACK signal for an unlink ``to_pid`` (local) started."""
        proc = self.processes_.get(to_pid)
        if proc is not None:
            proc.unlink_acked(from_pid, unlink_id)

    def on_link_exit(self, from_pid: Pid, to_pid: Pid, reason: Any) -> None:
        """An exit signal due to a link: ``from_pid`` exited, or it is on a
        node the connection to which was lost. ``to_pid`` (local) reacts only
        if its link is active; reason ``normal`` just ends the link."""
        proc = self.processes_.get(to_pid)
        if proc is None or not proc.link_broken(from_pid):
            return
        if not (isinstance(reason, Atom) and reason == "normal"):
            proc.exit(reason)

    def on_dist_node_down(self, node_name: str) -> None:
        """The connection to ``node_name`` is gone, or could not be set up.
        As in OTP, every link and monitor over it ends with reason
        ``noconnection``: local processes get the exit signal or the
        'DOWN' message, once each; the monitors that processes of that node
        held on local ones end silently."""
        noconnection = Atom("noconnection")
        for proc in list(self.processes_.values()):
            for pid in proc.links_to_node(node_name):
                self.on_link_exit(pid, proc.pid_, noconnection)
            for ref, pid in proc.monitors_to_node(node_name).items():
                self.on_monitor_exit(pid, proc.pid_, ref, noconnection)
            proc.forget_monitors_from_node(node_name)

    def _link_exit(self, sender: Pid, receiver: Pid, reason: Any) -> Optional[_Queued]:
        """Deliver the exit signal of a link from ``sender`` to ``receiver``,
        or queue it for the receiver's node."""
        if receiver.is_local_to(self):
            self.on_link_exit(sender, receiver, reason)
            return None
        node = receiver.node_name_
        return node, self._dist_enqueue(node, ("exit", sender, receiver, reason))

    def monitor_process(
        self,
        origin_pid: Pid,
        target: Union[Atom, Pid],
        ref: Optional[Reference] = None,
    ) -> Reference:
        """Locate the process referenced by the target and place the origin
        pid into its ``monitors_`` collection. When something happens to the
        ``target``, a special message will be sent to the ``origin``.
        Remote targets are supported.

        :param ref: If not None, will be reused, else a new random ref will
            be generated.
        :type ref: None or term.reference.Reference
        :type origin_pid: term.pid.Pid
        :param origin_pid: The (possibly remote) process who will be
            monitoring the target from now and wants to know when we exit.
        :type target: term.pid.Pid or term.atom.Atom
        :param target: Name or pid of a monitor target process.
        :rtype: term.reference.Reference
        :raises pyrlang.node.ProcessNotFoundError: if target does not exist.
        """
        target_pid = self.where_is(target)
        m_ref = (
            ref
            if ref is not None
            else Reference.create(
                node_name=self.node_name_, creation=self.dist_.creation_
            )
        )

        if not origin_pid.is_local_to(self):
            # Origin is remote and wants to monitor local process
            return self._monitor_local_process(origin_pid, target_pid, m_ref)
        if target_pid.is_local_to(self):
            # Target is local and we notify a local process
            return self._monitor_local_process(origin_pid, target_pid, m_ref)
        # Target is remote and a dist_proto message has to be sent
        return self._monitor_remote_process(origin_pid, target_pid, m_ref)

    def _monitor_remote_process(
        self, origin_pid: Pid, target_pid: Pid, ref: Reference
    ) -> Reference:
        monitor_msg = ("monitor_p", origin_pid, target_pid, ref)
        self._dist_enqueue(target_pid.node_name_, monitor_msg)

        # if the origin is local, register monitor in it. Remote pids are
        # handled by the remote
        assert origin_pid.is_local_to(self)
        origin_p = self.where_is_process(origin_pid)
        origin_p.add_monitor(pid=target_pid, ref=ref)  # type: ignore[union-attr]  # pre-existing: None if origin is not registered
        return ref

    def _monitor_local_process(
        self, origin_pid: Pid, target_pid: Pid, ref: Reference
    ) -> Reference:
        """Monitor a local target."""
        target_proc = self.processes_.get(target_pid, None)

        if target_proc is not None:
            target_proc.add_monitored_by(pid=origin_pid, ref=ref)
        else:
            raise ProcessNotFoundError("Monitor target %s does not exist" % target_pid)

        # if the origin is local, register monitor in it.
        # Remotely set monitors have remote origin
        if origin_pid.is_local_to(self):
            origin_p = self.where_is_process(origin_pid)
            origin_p.add_monitor(pid=target_proc.pid_, ref=ref)  # type: ignore[union-attr]  # pre-existing: None if origin is not registered
        return ref

    async def demonitor_process(
        self, origin_pid: Pid, target: Union[Atom, Pid], ref: Reference
    ) -> None:
        """Locate the process ``target`` and remove the ``origin`` from its
        ``monitors_`` collection. This does not trigger any notifications
        or signals to the ``origin``.

        :param ref: Reference which you received when setting up a monitor.
        :type ref: term.reference.Reference
        :type origin_pid: Pid
        :param origin_pid: The process who was monitoring the target before
        :type target: Pid or Atom
        :param target: Name or pid of a monitor target process, possibly
            it does not exist
        :raises ProcessNotFound: if target does not exist
        """
        target_pid = self.where_is(target)

        LOG.debug("demonitor orig=%s target=%s ref=%s", origin_pid, target_pid, ref)

        if not origin_pid.is_local_to(self):
            # Remote node monitored us but now wants to release
            return self._demonitor_local_process(origin_pid, target_pid, ref=ref)
        if target_pid.is_local_to(self):
            # Target process is local for this node
            return self._demonitor_local_process(origin_pid, target_pid, ref=ref)
        # Target process is remote: DEMONITOR_P
        await self._demonitor_remote_process(origin_pid, target_pid, ref=ref)

    async def _demonitor_remote_process(
        self, origin_pid: Pid, target_pid: Pid, ref: Reference
    ) -> None:
        origin_p = self.where_is_process(origin_pid)
        if origin_p is not None:
            origin_p.remove_monitor(pid=target_pid, ref=ref)
        monitor_msg = ("demonitor_p", origin_pid, target_pid, ref)
        await self.dist_command(
            receiver_node=target_pid.node_name_, message=monitor_msg
        )

    def on_demonitor(
        self, origin_pid: Pid, target: Union[Atom, Pid], ref: Reference
    ) -> None:
        """A DEMONITOR_P signal: the remote ``origin_pid`` removes its
        monitor ``ref`` on the local ``target``, if that is still there."""
        if self.where_is_process(target) is not None:
            self._demonitor_local_process(origin_pid, self.where_is(target), ref)

    def on_monitor_exit(
        self, monitored: Union[Atom, Pid], owner: Pid, ref: Reference, reason: Any
    ) -> None:
        """The monitor ``ref`` that the local process ``owner`` holds on
        ``monitored`` fired. Unless it was removed before, the monitor ends
        and ``owner`` gets ``{'DOWN', Ref, process, Monitored, Reason}``;
        as in OTP, a demonitored monitor delivers nothing."""
        proc = self.processes_.get(owner)
        if proc is None or not proc.monitor_fired(ref):
            return
        down = (Atom("DOWN"), ref, Atom("process"), monitored, reason)
        sender = monitored if isinstance(monitored, Pid) else None
        self._send_local(owner, down, sender)

    def release_monitor(self, origin: Pid, target: Pid, ref: Reference) -> None:
        """Remove the monitor ``ref`` that the local ``origin`` holds on
        ``target``, because ``origin`` exits: at once for a local target,
        with DEMONITOR_P for a remote one."""
        if target.is_local_to(self):
            proc = self.processes_.get(target)
            if proc is not None:
                proc.remove_monitored_by(pid=origin, ref=ref)
            return
        # If the other node is gone, the monitor went with it.
        self._dist_enqueue(target.node_name_, ("demonitor_p", origin, target, ref))

    def _start_task(self, coro: Coroutine[Any, Any, None]) -> "asyncio.Task[None]":
        """Run ``coro`` in a task that the node keeps until it is done."""
        task = self._event_loop.create_task(coro)
        self._tasks.add(task)
        task.add_done_callback(self._tasks.discard)
        return task

    def _demonitor_local_process(
        self, origin_pid: Pid, target_pid: Pid, ref: Reference
    ) -> None:
        target_proc = self.processes_.get(target_pid, None)
        if target_proc is not None:
            target_proc.remove_monitored_by(ref=ref, pid=origin_pid)
        else:
            raise ProcessNotFoundError(
                "Demonitor target %s does not exist" % target_pid
            )

        # if the origin is local, unregister monitor from it
        # Remotely set monitors have remote origin
        if origin_pid.is_local_to(self):
            origin_p = self.where_is_process(origin_pid)
            origin_p.remove_monitor(ref=ref, pid=target_pid)  # type: ignore[union-attr]  # pre-existing: None if origin is not registered

    def destroy(self) -> None:
        """Closes incoming and outgoing connections and destroys the local
        node. This is Python, so some refs from running async handlers
        may remain.
        """
        self.is_exiting_ = True

        import copy

        all_processes = copy.copy(self.processes_)
        for p in all_processes.values():
            p.exit(Atom("killed"))
        self.processes_.clear()
        self.reg_names_.clear()
        self.aliases_.clear()

        for dproto in self.dist_nodes_.values():
            dproto.destroy()
        self.dist_nodes_.clear()
        for pending in self._dist_pending.values():
            pending.done_.cancel()
        self._dist_pending.clear()

        self.dist_.destroy()
        self._loop_task.cancel()
        for task in list(self._tasks):
            task.cancel()
        if not self._started.done():
            self._started.set_exception(
                NodeException("Node %s was destroyed" % self.node_name_)
            )
            self._started.exception()
        self.node_db.remove(self.node_name_)
        self.__completed_future.set_result(True)
        del self

    def exit_process(self, sender: Optional[Pid], receiver: Pid, reason: Any) -> None:
        """Send an exit signal (Erlang's ``exit/2``) to a local or remote
        process. One to another node is queued behind what was sent there
        before; nothing waits."""
        if receiver.is_local_to(self):
            recvp = self.processes_.get(receiver, None)
            if recvp is not None:
                recvp.exit(reason=reason)
            return
        message = ("exit2", sender, receiver, reason)
        self._dist_enqueue(receiver.node_name_, message)

    def send_monitor_exit(
        self, monitored: Union[Atom, Pid], owner: Pid, ref: Reference, reason: Any
    ) -> None:
        """Tell the remote ``owner`` of a monitor that ``monitored`` (a local
        process, or the name it was monitored by) is down: MONITOR_P_EXIT.
        If that node is gone, its monitor ended with 'noconnection'."""
        message = ("monitor_p_exit", monitored, owner, ref, reason)
        self._dist_enqueue(owner.node_name_, message)

    def send_link_exit_notification(
        self, sender: Optional[Pid], receiver: Pid, reason: Any
    ) -> None:
        """Deliver the exit signal of a link from ``sender``, which exits,
        to a local or remote process. If the receiver's node is gone, it saw
        'noconnection' for the link."""
        if sender is not None:
            self._link_exit(sender=sender, receiver=receiver, reason=reason)

    def get_loop(self) -> asyncio.AbstractEventLoop:
        return self._event_loop

    def run(self) -> None:
        self._event_loop.run_until_complete(self.__completed_future)
