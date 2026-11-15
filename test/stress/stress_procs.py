"""Python processes of the stress harness (plan step PYRL-22).

Both Pyrlang nodes of a stress test run them: the node inside pytest and
``py_peer.py``. They are driven only by messages from
``stress_driver.erl``:

- ``stress_echo``: sends every message back to its sender, unchanged.
- ``stress_relay``: ``{relay, Dest, Msg}`` sends ``Msg`` on to ``Dest``
  (a pid, an alias or ``{Name, Node}``).
- ``stress_gen``: a ``GenServer`` whose calls return the request.
- ``stress_ctl``: answers ``{info, From}`` and ``{state, From}``, and runs
  the Python ends of fan-out (``{fan_out, ...}``) and of calls to Erlang's
  ``rex`` (``{rpc, ...}``).
- Churn targets (long-lived) and ``stress_py:worker/0`` (spawned from
  Erlang), the Python ends of the signal churn.
"""

import asyncio
import logging
import random
from typing import Any, Optional

from term import Atom, Pid, Reference

from pyrlang import errors
from pyrlang.gen.decorators import call
from pyrlang.gen.gen_server import GenServer, GenServerInterface
from pyrlang.node import Node
from pyrlang.process import Process

LOG = logging.getLogger(__name__)

# Seconds a Python caller waits for rex, as the Erlang callers do.
CALL_TIMEOUT = 30.0

# Long-lived Python processes that Erlang links to and monitors.
N_TARGETS = 8


def _a(name: str) -> Atom:
    return Atom(name)


def _is(msg: Any, tag: str, arity: int) -> bool:
    """``msg`` is a tuple of ``arity`` elements starting with atom ``tag``."""
    return isinstance(msg, tuple) and len(msg) == arity and msg[0] == _a(tag)


def _dest(dest: Any) -> Any:
    """Erlang's ``{Name, Node}`` as ``Node.send`` wants it: ``(Node, Name)``."""
    if isinstance(dest, tuple) and len(dest) == 2:
        name, node = dest
        return (node, name)
    return dest


# Holds the tasks the stress processes start, so that none is dropped
# while it runs.
class Tasks:
    def __init__(self) -> None:
        self.tasks_: set[asyncio.Task[Any]] = set()

    def start(self, coro: Any) -> "asyncio.Task[Any]":
        task = asyncio.get_running_loop().create_task(coro)
        self.tasks_.add(task)
        task.add_done_callback(self._done)
        return task

    def _done(self, task: "asyncio.Task[Any]") -> None:
        self.tasks_.discard(task)
        if not task.cancelled() and task.exception() is not None:
            LOG.error("Stress task failed: %r", task.exception())


# stress_echo: every message goes back to its sender.
class Echo(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.get_node().register_name(self, _a("stress_echo"))
        self.alias_ = self.alias()
        self.no_sender_ = 0  # messages that came without a sender

    def handle_message_from(self, sender: Optional[Pid], msg: Any) -> None:
        if sender is None:
            self.no_sender_ += 1
            return
        self.get_node().send_nowait(self.pid_, sender, msg)


# stress_relay: {relay, Dest, Msg} -> Msg to Dest.
class Relay(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.get_node().register_name(self, _a("stress_relay"))
        self.junk_ = 0

    def handle_message_from(self, sender: Optional[Pid], msg: Any) -> None:
        if not _is(msg, "relay", 3):
            self.junk_ += 1
            return
        self.get_node().send_nowait(self.pid_, _dest(msg[1]), msg[2])


# stress_gen: gen_server:call returns the request.
class StressGen(GenServer):
    def __init__(self) -> None:
        super().__init__()
        self.get_node().register_name(self, _a("stress_gen"))

    @call(1, lambda _msg: True)
    def handle_call(self, msg: Any) -> Any:
        return msg


# A long-lived process that Erlang links to and monitors.
class Target(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)

    def handle_one_inbox_message(self, msg: Any) -> None:
        pass


# stress_py:worker/0, spawned by Erlang; does what it is told.
class ChurnWorker(Process):
    def __init__(self, stress: "Stress") -> None:
        super().__init__(passive=True)
        self.stress_ = stress
        self.watching_: dict[Reference, tuple[Pid, Pid]] = {}

    def handle_one_inbox_message(self, msg: Any) -> None:
        node = self.get_node()
        if _is(msg, "exit", 2):
            self.exit(msg[1])
        elif _is(msg, "link", 2):
            # LINK goes out before the reply: both are queued in this order.
            who = msg[1]
            self.stress_.tasks_.start(node.link(self.pid_, who))
            node.send_nowait(self.pid_, who, (_a("linked"), self.pid_))
        elif _is(msg, "unlink", 2):
            who = msg[1]
            self.stress_.tasks_.start(node.unlink(self.pid_, who))
            node.send_nowait(self.pid_, who, (_a("unlinked"), self.pid_))
        elif _is(msg, "monitor", 3):
            _, who, report_to = msg
            ref = node.monitor_process(self.pid_, who)
            self.watching_[ref] = (who, report_to)
            node.send_nowait(self.pid_, report_to, (_a("monitoring"), self.pid_, who))
        elif _is(msg, "DOWN", 5):
            # Every 'DOWN' is forwarded, so that a duplicate shows.
            _, ref, _, pid, reason = msg
            watched = self.watching_.get(ref)
            if watched is not None:
                report = (_a("py_down"), self.pid_, pid, reason)
                node.send_nowait(self.pid_, watched[1], report)


# A process that calls Erlang's rex: replies arrive in its inbox.
class Caller(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)

    def handle_one_inbox_message(self, msg: Any) -> None:
        self.inbox_.put_nowait(msg)


# A process that sends fan-out messages; it receives nothing.
class Sender(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)

    def handle_one_inbox_message(self, msg: Any) -> None:
        pass


# stress_ctl: what Erlang asks the node for, and the Python ends of
# fan-out and of calls to rex.
class Ctl(Process):
    def __init__(self, stress: "Stress") -> None:
        super().__init__(passive=True)
        self.stress_ = stress
        self.get_node().register_name(self, _a("stress_ctl"))

    def handle_one_inbox_message(self, msg: Any) -> None:
        st = self.stress_
        node = self.get_node()
        me = _a(node.node_name_)
        if _is(msg, "info", 2):
            info = {
                _a("echo"): st.echo_.pid_,
                _a("echo_alias"): st.echo_.alias_,
                _a("relay"): st.relay_.pid_,
                _a("gen"): st.gen_.pid_,
                _a("targets"): [t.pid_ for t in st.targets_],
                _a("codec"): _a(st.codec_),
            }
            node.send_nowait(self.pid_, msg[1], (_a("stress_info"), me, info))
        elif _is(msg, "state", 2):
            node.send_nowait(self.pid_, msg[1], (_a("py_state"), me, st.state()))
        elif _is(msg, "fan_out", 6):
            _, coord, receivers, pool, ms, n = msg
            st.tasks_.start(st.fan_out(coord, receivers, pool, ms / 1000.0, n))
        elif _is(msg, "rpc", 6):
            _, coord, rex, pool, ms, n = msg
            st.tasks_.start(st.rpc(coord, rex, pool, ms / 1000.0, n))
        elif _is(msg, "hello", 2):
            node.send_nowait(self.pid_, msg[1], (_a("hello"), me))


# The stress processes of one node and what they share.
class Stress:
    def __init__(self, node: Node, seed: int, codec: str) -> None:
        self.node_ = node
        self.seed_ = seed
        self.codec_ = codec
        self.tasks_ = Tasks()
        self.workers_: list[ChurnWorker] = []
        self.callers_: list[Caller] = []
        self.echo_ = Echo()
        self.relay_ = Relay()
        self.gen_ = StressGen()
        self.targets_ = [Target() for _ in range(N_TARGETS)]
        self.ctl_ = Ctl(self)
        node.register_spawnable("stress_py", "worker", self._new_worker)

    def _new_worker(self) -> ChurnWorker:
        self.workers_ = [w for w in self.workers_ if not w.is_exiting_]
        worker = ChurnWorker(self)
        self.workers_.append(worker)
        return worker

    def _rng(self, *parts: Any) -> random.Random:
        return random.Random("%d %s %r" % (self.seed_, self.node_.node_name_, parts))

    def state(self) -> dict[Atom, Any]:
        """What is left on this node: links and monitors of the long-lived
        processes, and spawned workers that are still alive."""
        procs: list[Process] = [self.echo_, self.relay_, self.gen_, self.ctl_]
        procs += self.targets_
        procs += self.callers_
        return {
            _a("links"): sum(len(p.links()) for p in procs),
            _a("monitors"): sum(len(p.monitors()) for p in procs),
            _a("monitored_by"): sum(len(p.monitored_by()) for p in procs),
            _a("workers_alive"): sum(1 for w in self.workers_ if not w.is_exiting_),
            _a("echo_no_sender"): self.echo_.no_sender_,
            _a("relay_junk"): self.relay_.junk_,
        }

    async def fan_out(
        self,
        coord: Pid,
        receivers: list[tuple[Pid, Reference]],
        pool: list[tuple[int, Any]],
        seconds: float,
        n_senders: int,
    ) -> None:
        """Python processes send sequenced messages to every receiver, by
        pid or alias, until ``seconds`` are over; then an end marker each.
        ``coord`` learns what was sent: ``{fan_out_sent, Node, [{Tag,
        Receiver, LastSeq}]}``."""
        loop = asyncio.get_running_loop()
        deadline = loop.time() + seconds
        me = _a(self.node_.node_name_)

        async def one(i: int) -> list[tuple[Any, Pid, int]]:
            sender = Sender()
            rng = self._rng("fan_out", coord, i)
            seqs = [0] * len(receivers)
            tags = [(me, _a("fan_out"), i, j) for j in range(len(receivers))]
            dests = [r[(i + j) % 2] for j, r in enumerate(receivers)]
            while loop.time() < deadline:
                for j, dest in enumerate(dests):
                    seqs[j] += 1
                    msg = (tags[j], seqs[j], pool[rng.randrange(len(pool))])
                    await self.node_.send(sender.pid_, dest, msg)
                await asyncio.sleep(0)
            for j, dest in enumerate(dests):
                await self.node_.send(sender.pid_, dest, (tags[j], _a("eos"), seqs[j]))
            sender.exit(_a("normal"))
            return [(tags[j], receivers[j][0], seqs[j]) for j in range(len(receivers))]

        sent = await asyncio.gather(*(one(i) for i in range(n_senders)))
        streams = [s for one_sender in sent for s in one_sender]
        await self.node_.send(self.ctl_.pid_, coord, (_a("fan_out_sent"), me, streams))

    async def rpc(
        self,
        coord: Pid,
        rex: Pid,
        pool: list[tuple[int, Any]],
        seconds: float,
        n_callers: int,
    ) -> None:
        """Python processes call ``stress_driver:verify(Hash, Payload)``
        through ``rex`` until ``seconds`` are over; ``coord`` gets the
        counts: ``{rpc_done, Node, #{calls, ok, bad, timeouts}}``."""
        loop = asyncio.get_running_loop()
        deadline = loop.time() + seconds

        async def one(i: int) -> dict[str, int]:
            caller = Caller()
            self.callers_.append(caller)
            rng = self._rng("rpc", coord, i)
            gsi = GenServerInterface(caller, rex)
            counts = {"calls": 0, "ok": 0, "bad": 0, "timeouts": 0}
            while loop.time() < deadline:
                h, p = pool[rng.randrange(len(pool))]
                request = (
                    _a("call"),
                    _a("stress_driver"),
                    _a("verify"),
                    [h, p],
                    _a("user"),
                )
                counts["calls"] += 1
                try:
                    res = await gsi.call(request, timeout=CALL_TIMEOUT)
                except errors.ProcessTimeoutError:
                    counts["timeouts"] += 1
                    break  # the caller's inbox is out of step now
                counts["ok" if res == _a("ok") else "bad"] += 1
            return counts

        results = await asyncio.gather(*(one(i) for i in range(n_callers)))
        total = {
            _a(k): sum(r[k] for r in results)
            for k in ("calls", "ok", "bad", "timeouts")
        }
        me = _a(self.node_.node_name_)
        await self.node_.send(self.ctl_.pid_, coord, (_a("rpc_done"), me, total))


def install(node: Node, seed: int, codec: str) -> Stress:
    """Start the stress processes on ``node``."""
    return Stress(node, seed, codec)
