"""Overload, flow control and faults under load (plan step PYRL-23).

Two floods, each with the Python EPMD, the Pyrlang node of this pytest
process, a second Pyrlang node in its own OS process (``py_peer.py``) and
three BEAM nodes (``+S N:N``, ``net_ticktime`` 8), two loaded and one that
only probes:

- ``test_flood_slow_consumer``: every scheduler of the two loaded nodes
  (oldest and newest release, ``+zdbbl 64``) floods ``overload_slow`` on
  both Pyrlang nodes, a consumer that sleeps 1 ms per message. Reading
  from those connections pauses, so the BEAM senders are suspended
  (``busy_dist_port``, seen through ``erlang:system_monitor/2``).
- ``test_flood_slow_erlang_receiver``: Python processes of both Pyrlang
  nodes flood ``overload_sink`` on the two loaded nodes with ``await
  Node.send``. OTP reads its distribution input without flow control, so
  the receivers are made slow at the TCP level: the test stops their BEAM
  processes (SIGSTOP) for 150 ms of every 200 ms. The Python senders must
  wait (stalls are counted) instead of buffering.

Each runs two floods of ``SECONDS/2`` and checks: the RSS of ``py_peer``
(from ``/proc/<pid>/status``) stays below ``RSS_BOUND_MB``; after each
drain the memory blocks its Python has allocated are within 1% of the
baseline, and the RSS after the second drain is within 20% of that after
the first (freed memory stays with the allocators, so RSS does not go
back to the baseline; it must not grow); round trips from the unloaded
BEAM node to ``stress_echo`` (another Python process) stay below 2 s at
p99; every message arrives once, unaltered, in order;
``len(asyncio.all_tasks())`` here returns to its baseline.

Five faults, each hitting a victim BEAM node (newest release) while the
PYRL-22 patterns run between the other nodes; the victim is connected to
the Pyrlang nodes only. Python processes on both Pyrlang nodes are linked
to, and monitor, processes of the victim (``overload_watch`` on the pytest
node collects what they see):

- ``erlang:disconnect_node/1`` on the victim, for both Pyrlang nodes;
- ``kill -9`` of the victim;
- SIGSTOP for 3 s (less than the tick time: nothing may happen) and for
  twice the tick time (the connections are given up);
- ``kill -9``, then a new victim under the same name (a new creation).

After each: the PYRL-22 checks hold for the surviving traffic; every
linked Python process exits with ``noconnection`` and every monitoring one
gets one ``'DOWN'`` with ``noconnection``, exactly once (none at all for
the short stop); the victim, or its successor, then exchanges messages
with both Pyrlang nodes normally; messages to pids of the old incarnation
reach no process of the new one.

Deselected unless ``-m`` names ``stress``; knobs as in ``test_stress.py``.
"""

import asyncio
import os
import re
import signal
import statistics
import threading
import time
from pathlib import Path
from typing import Any, Optional

import pytest
from conftest import TIMEOUT, ErlNode, Otp, started_node
from term import Atom, Pid, codec
from test_stress import (  # noqa: F401  (fixtures used by name)
    NET_TICKTIME,
    PATTERNS,
    SCHEDULERS,
    SECONDS,
    SEED,
    Extra,
    PyPeer,
    _eval_all,
    _plain,
    _prepared,
    _run,
    _seeded,
    _watched_loop,
    epmd,
    release_pair,
    stress_procs,
)

pytestmark = [pytest.mark.erlang, pytest.mark.stress]

# Peak RSS of py_peer during a flood, MB. Its receive backlog is at most
# 2 connections x (10 000 messages or 32 MiB) by default.
RSS_BOUND_MB = 400

# Round trips of the latency probe, p99, microseconds.
PROBE_P99_US = 2_000_000

# Seconds the floods may need to drain after they stop.
FLOOD_DRAIN = 120

# Python processes per Pyrlang node that link to, and that monitor, the
# victim's processes.
WATCHERS = 8

# When the fault hits, seconds after the traffic started.
FAULT_AT = max(5.0, SECONDS / 3)

BASE_ARGS = (
    "+S",
    "%d:%d" % (SCHEDULERS, SCHEDULERS),
    "-kernel",
    "net_ticktime",
    str(NET_TICKTIME),
)


def _rss_kb(pid: int) -> int:
    with open("/proc/%d/status" % pid, encoding="ascii") as f:
        for line in f:
            if line.startswith("VmRSS:"):
                return int(line.split()[1])
    raise RuntimeError("no VmRSS for %d" % pid)


# Samples the RSS of a process every 0.25 s, from outside it, in a thread
# (so that it counts no task of the loop).
class RssSampler:
    def __init__(self, pid: int) -> None:
        self.pid_ = pid
        self.samples_: list[tuple[float, int]] = []
        self.stop_ = threading.Event()
        self.thread_ = threading.Thread(target=self._run, daemon=True)
        self.thread_.start()

    def _run(self) -> None:
        while not self.stop_.wait(0.25):
            try:
                self.samples_.append((time.monotonic(), _rss_kb(self.pid_)))
            except (OSError, RuntimeError):
                return  # the process ended

    def since(self, t0: float) -> list[int]:
        return [kb for t, kb in list(self.samples_) if t >= t0]

    def stop(self) -> None:
        self.stop_.set()
        self.thread_.join(5)


# Stops some OS processes for `stopped` s of every `period` s, in a thread.
class Throttle:
    def __init__(self, pids: list[int], stopped: float, period: float) -> None:
        self.pids_ = pids
        self.stopped_ = stopped
        self.period_ = period
        self.stop_ = threading.Event()
        self.thread_ = threading.Thread(target=self._run, daemon=True)
        self.thread_.start()

    def _signal(self, sig: int) -> None:
        for pid in self.pids_:
            try:
                os.kill(pid, sig)
            except ProcessLookupError:
                pass

    def _run(self) -> None:
        try:
            while not self.stop_.is_set():
                self._signal(signal.SIGSTOP)
                time.sleep(self.stopped_)
                self._signal(signal.SIGCONT)
                self.stop_.wait(self.period_ - self.stopped_)
        finally:
            self._signal(signal.SIGCONT)

    def stop(self) -> None:
        self.stop_.set()
        self.thread_.join(5)
        self._signal(signal.SIGCONT)


async def _eval(beam: ErlNode, expr: str, timeout: float = TIMEOUT) -> str:
    return await asyncio.to_thread(beam.eval, expr, timeout)


async def _os_pid(beam: ErlNode) -> int:
    return int((await _eval(beam, "os:getpid().")).strip('"'))


async def _connect(beam: ErlNode, pys: list[str]) -> None:
    """The BEAM node connects to the Pyrlang nodes (and nothing else)."""
    names = ", ".join("'%s'" % p for p in pys)
    result = await _eval(beam, "lists:usort([net_adm:ping(N) || N <- [%s]])." % names)
    assert result == "[pong]", beam.log()


def _read(path: Path) -> Any:
    return _plain(codec.binary_to_term(path.read_bytes())[0])


async def _until(check: Any, seconds: float) -> bool:
    deadline = time.monotonic() + seconds
    while not check():
        if time.monotonic() > deadline:
            return False
        await asyncio.sleep(0.25)
    return True


#
# Floods
#


async def _run_flood(
    pair: tuple[Otp, Otp], slow: str, epmd_port: int, tmp_path: Path
) -> None:
    """``slow``: ``consumer`` (Python reads slowly) or ``erlang`` (the
    Erlang receivers' nodes run a quarter of the time)."""
    print("PYRLANG_STRESS_SEED=%d" % SEED)
    oldest, newest = pair
    loaded_args = BASE_ARGS + (("+zdbbl", "64") if slow == "consumer" else ())
    peer = PyPeer(epmd_port, "native", tmp_path / "py_peer.log")
    rss = RssSampler(peer.proc_.pid)
    beams: list[ErlNode] = []
    throttle: Optional[Throttle] = None
    problems: list[str] = []
    try:
        async with _watched_loop() as (py_errors, loop_errors):
            async with started_node(epmd_port, net_ticktime=NET_TICKTIME) as node:
                own_codec = codec.co_impl.__name__.rsplit(".", 1)[1]
                stress_procs.install(node, SEED, own_codec)
                await peer.ready()
                loaded = [
                    ErlNode(oldest, epmd_port, args=loaded_args),
                    ErlNode(newest, epmd_port, args=loaded_args),
                ]
                prober = ErlNode(newest, epmd_port, args=BASE_ARGS)
                beams = loaded + [prober]
                names = await _eval_all(beams, "node().", TIMEOUT)
                assert names == ["'%s'" % b.name for b in beams]
                pys = [node.node_name_, peer.name]
                for b in beams:
                    await _connect(b, pys)
                role = "flood" if slow == "consumer" else "sink"
                probe = "overload_driver:probe_start([%s])." % ", ".join(
                    "'%s'" % p for p in pys
                )
                assert await _eval(prober, probe) == "ok"
                await asyncio.sleep(3)
                baseline = statistics.median(rss.since(time.monotonic() - 2.5))
                blocks0 = await peer.blocks()
                tasks0 = len(asyncio.all_tasks())
                rounds = []
                for i in range(2):
                    cfg = "#{pys => [%s], seconds => %d, seed => %d, senders => %d}" % (
                        ", ".join("'%s'" % p for p in pys),
                        SECONDS // 2,
                        SEED + i,
                        SCHEDULERS,
                    )
                    setup = "overload_driver:%s_setup(%s)." % (role, cfg)
                    assert await _eval_all(loaded, setup, 90) == ["ok"] * 2
                    go = time.monotonic()
                    go_expr = "overload_driver:%s_go()." % role
                    assert await _eval_all(loaded, go_expr, TIMEOUT) == ["ok"] * 2
                    if slow == "erlang":
                        pids = [await _os_pid(b) for b in loaded]
                        throttle = Throttle(pids, 0.15, 0.2)
                    await asyncio.sleep(SECONDS // 2)
                    if throttle is not None:
                        throttle.stop()
                        throttle = None
                    paths = [tmp_path / ("loaded%d_%d.etf" % (i, j)) for j in range(2)]
                    ms = FLOOD_DRAIN * 1000
                    results = await asyncio.gather(
                        *(
                            _eval(
                                b,
                                'overload_driver:%s_result(%d, "%s").'
                                % (role, ms, p.as_posix()),
                                FLOOD_DRAIN + 40,
                            )
                            for b, p in zip(loaded, paths)
                        )
                    )
                    assert list(results) == ["ok"] * 2, _seeded("results: %s" % results)
                    drained = time.monotonic()
                    tasks_back = await _until(
                        lambda: len(asyncio.all_tasks()) <= tasks0, 30
                    )
                    await asyncio.sleep(3)
                    rounds.append(
                        {
                            "summaries": [_read(p) for p in paths],
                            "drain_s": round(drained - go - SECONDS // 2),
                            "peak": max(rss.since(go)),
                            "rss": statistics.median(rss.since(time.monotonic() - 2.5)),
                            "blocks": await peer.blocks(),
                            "tasks_back": tasks_back,
                            "tasks": len(asyncio.all_tasks()),
                        }
                    )
                probe_path = tmp_path / "probe.etf"
                assert (
                    await _eval(
                        prober,
                        'overload_driver:probe_result("%s").' % probe_path.as_posix(),
                    )
                    == "ok"
                )
                report = await peer.stop()
            problems += ["pytest node: %s" % e for e in py_errors]
            problems += ["pytest node loop: %s" % e for e in loop_errors]
        problems += ["py_peer: %s" % e for e in report["errors"]]
        problems += ["py_peer loop: %s" % e for e in report["loop_errors"]]
        probes = _read(probe_path)
        mb = 1024
        print(
            "flood %s: py_peer RSS baseline %.0f MB, blocks %d, tasks %d; %s; "
            "probes %s"
            % (
                slow,
                baseline / mb,
                blocks0,
                tasks0,
                [
                    "peak %.0f MB, after %.0f MB, blocks %d, tasks %d, drained in %d s"
                    % (
                        r["peak"] / mb,
                        r["rss"] / mb,
                        r["blocks"],
                        r["tasks"],
                        r["drain_s"],
                    )
                    for r in rounds
                ],
                probes,
            )
        )
        for i, r in enumerate(rounds):
            print("flood %s round %d: %s" % (slow, i + 1, r["summaries"]))
            if r["peak"] > RSS_BOUND_MB * mb:
                problems.append(
                    "round %d: py_peer RSS peak %.0f MB" % (i, r["peak"] / mb)
                )
            if abs(r["blocks"] - blocks0) > blocks0 / 100:
                problems.append(
                    "round %d: py_peer blocks %d, baseline %d"
                    % (i, r["blocks"], blocks0)
                )
            if not r["tasks_back"]:
                problems.append(
                    "round %d: tasks %d, before %d" % (i, r["tasks"], tasks0)
                )
            for s in r["summaries"]:
                problems += _check_flood(s, slow)
            if slow == "erlang":
                stalls = sum(
                    st["stalls"] for s in r["summaries"] for _, st in s["py_stats"]
                )
                if not stalls:
                    problems.append("round %d: no Python send ever waited" % i)
        if rounds[1]["rss"] > 1.2 * rounds[0]["rss"]:
            problems.append(
                "py_peer RSS grows: %.0f MB after the first flood, %.0f MB after the second"
                % (rounds[0]["rss"] / mb, rounds[1]["rss"] / mb)
            )
        for p in probes:
            lat = p["lat"]
            if p["timeouts"] or not lat["n"] or lat["p99_us"] > PROBE_P99_US:
                problems.append("probe to %s: %r" % (p["py"], p))
        assert not problems, _seeded(
            "%d problems:\n%s" % (len(problems), "\n".join(problems[:60]))
        )
    finally:
        if throttle is not None:
            throttle.stop()
        rss.stop()
        for b in beams:
            b.stop()
        peer.kill()


def _check_flood(s: dict[str, Any], slow: str) -> list[str]:
    where = "%s" % s["node"]
    problems = []
    check = s["check"]
    if check["bad"] or not check["ok"]:
        problems.append("%s: streams %r" % (where, check))
    if slow == "consumer":
        if s["crashed"]:
            problems.append("%s: flooders crashed %r" % (where, s["crashed"]))
        if not s["busy"]:
            problems.append("%s: no busy_dist_port" % where)
    elif s["reports"] != 2:
        problems.append("%s: %d flood reports" % (where, s["reports"]))
    return problems


@pytest.mark.asyncio
async def test_flood_slow_consumer(
    release_pair: tuple[Otp, Otp], epmd: int, tmp_path: Path
) -> None:
    await _run_flood(release_pair, "consumer", epmd, tmp_path)


@pytest.mark.asyncio
async def test_flood_slow_erlang_receiver(
    release_pair: tuple[Otp, Otp], epmd: int, tmp_path: Path
) -> None:
    await _run_flood(release_pair, "erlang", epmd, tmp_path)


#
# Faults
#


# A victim node next to the PYRL-22 traffic, and the fault that hits it.
class Fault(Extra):
    def __init__(self, kind: str, otp: Otp, epmd_port: int, tmp_path: Path) -> None:
        self.kind_ = kind
        self.otp_ = otp
        self.epmd_port_ = epmd_port
        self.tmp_path_ = tmp_path
        self.victim_: Optional[ErlNode] = None
        self.reborn_: Optional[ErlNode] = None
        self.node_: Any = None
        self.pys_: list[str] = []

    def _cfg(self, **more: Any) -> str:
        items = [
            "pys => [%s]" % ", ".join("'%s'" % p for p in self.pys_),
            "watcher => '%s'" % self.node_.node_name_,
            "seconds => %d" % SECONDS,
            "seed => %d" % SEED,
        ] + ["%s => %s" % kv for kv in more.items()]
        return "#{%s}" % ", ".join(items)

    @property
    def watch_(self) -> stress_procs.Watch:
        watch = self.node_.where_is_process(Atom("overload_watch"))
        assert isinstance(watch, stress_procs.Watch)
        return watch

    async def setup(self, node: Any, peer: PyPeer) -> None:
        self.node_ = node
        self.pys_ = [node.node_name_, peer.name]
        self.victim_ = ErlNode(self.otp_, self.epmd_port_, args=BASE_ARGS)
        assert await _eval(self.victim_, "node().") == "'%s'" % self.victim_.name
        await _connect(self.victim_, self.pys_)
        setup = "overload_driver:victim_setup(%s)." % self._cfg(k=WATCHERS)
        assert await _eval(self.victim_, setup, 90) == "ok", self.victim_.log()
        assert len(self.watch_.expected_) == 2 * 2 * WATCHERS
        assert await _eval(self.victim_, "overload_driver:victim_go().") == "ok"

    def expected_error(self, text: str) -> bool:
        return self.victim_ is not None and self.victim_.name in text

    def stop(self) -> None:
        for beam in (self.victim_, self.reborn_):
            if beam is not None:
                try:
                    os.kill(beam.proc_.pid, signal.SIGCONT)
                except ProcessLookupError:
                    pass
                beam.stop()

    async def run(self) -> list[str]:
        assert self.victim_ is not None
        victim = self.victim_
        await asyncio.sleep(FAULT_AT)
        problems = []
        early = list(self.watch_.events_)
        if early:
            problems.append("events before the fault: %r" % early[:10])
        os_pid = await _os_pid(victim)
        print("fault %s at %.0f s" % (self.kind_, FAULT_AT))
        if self.kind_ == "disconnect":
            pys = ", ".join("'%s'" % p for p in self.pys_)
            await _eval(victim, "[erlang:disconnect_node(P) || P <- [%s]]." % pys)
        elif self.kind_ in ("kill", "restart"):
            os.kill(os_pid, signal.SIGKILL)
            await asyncio.to_thread(victim.proc_.wait, TIMEOUT)
        elif self.kind_.startswith("suspend"):
            stopped = 3.0 if self.kind_ == "suspend_short" else 2.0 * NET_TICKTIME
            os.kill(os_pid, signal.SIGSTOP)
            try:
                await asyncio.sleep(stopped)
            finally:
                os.kill(os_pid, signal.SIGCONT)
        lost = self.kind_ != "suspend_short"
        problems += await self._check_events(lost)
        if self.kind_ in ("disconnect", "suspend_long", "suspend_short"):
            problems += await self._check_victim(victim, lost)
        if self.kind_ == "restart":
            problems += await self._restart(victim)
        return ["%s: %s" % (self.kind_, p) for p in problems]

    async def _check_events(self, lost: bool) -> list[str]:
        """Exactly one ``noconnection`` per watcher if the connection was
        lost, none otherwise."""
        watch = self.watch_
        expected = dict(watch.expected_)

        def seen() -> set[Pid]:
            return {w for w, _, _ in watch.events_}

        if lost:
            await _until(lambda: seen() >= set(expected), 30)
            await asyncio.sleep(2)  # a duplicate would come now
        else:
            await asyncio.sleep(2 * NET_TICKTIME)
        problems = []
        events = list(watch.events_)
        for w, (kind, _anchor) in expected.items():
            got = [(what, r) for x, what, r in events if x == w]
            want = [("exit" if kind == "link" else "down", Atom("noconnection"))]
            if got != (want if lost else []):
                problems.append("watcher %s (%s): %r" % (w, kind, got))
        strangers = [e for e in events if e[0] not in expected]
        if strangers:
            problems.append("events of unknown processes: %r" % strangers[:10])
        return problems

    async def _check_victim(self, victim: ErlNode, lost: bool) -> list[str]:
        """The victim talks to both Pyrlang nodes again; what its own
        traffic and anchors saw."""
        problems = []
        exchange = "overload_driver:exchange([%s], 1000)." % ", ".join(
            "'%s'" % p for p in self.pys_
        )
        result = await _eval(victim, exchange, 120)
        if result != "ok":
            problems.append("exchange after the fault: %s" % result[:2000])
        path = self.tmp_path_ / "victim.etf"
        await _eval(
            victim,
            'overload_driver:victim_result(%d, "%s").'
            % ((SECONDS + 60) * 1000, path.as_posix()),
            SECONDS + 120,
        )
        s = _read(path)
        print("victim: %r" % s)
        echo = s["echo"]
        if echo["crashed"] or echo["stuck"] or echo["altered"] or echo["dup"]:
            problems.append("victim echo: %r" % echo)
        if not lost:
            if echo["lost"] or echo["timeouts"] or echo["received"] != echo["sent"]:
                problems.append("victim echo lost messages: %r" % echo)
            if s["anchor_exits"] or s["nodedown"]:
                problems.append("victim saw exits or nodedown: %r" % s)
        else:
            links = sorted(str(w) for kind, w in s["watchers"] if kind == "link")
            exits = sorted(str(w) for w, r in s["anchor_exits"] if r == "noconnection")
            others = [x for x in s["anchor_exits"] if x[1] != "noconnection"]
            if exits != links or others:
                problems.append("victim anchors' exits: %r" % s["anchor_exits"])
        return problems

    async def _restart(self, old: ErlNode) -> list[str]:
        """A new victim under the old name: it exchanges messages with both
        Pyrlang nodes; messages to the old incarnation's pids reach none
        of its processes."""
        problems = []
        new = ErlNode(self.otp_, self.epmd_port_, name=old.name, args=BASE_ARGS)
        self.reborn_ = new
        assert await _eval(new, "node().") == "'%s'" % old.name
        await _connect(new, self.pys_)
        watch = self.watch_
        cfg = self._cfg(catchers=5000)
        assert await _eval(new, "overload_driver:reborn(%s)." % cfg, 90) == "ok"
        assert await _until(lambda: watch.reborn_, TIMEOUT)
        _, catchers = watch.reborn_[0]
        # The old victim's anchors; the new one has processes with the same
        # numbers (namesakes), which must not get their messages.
        old_pids = sorted({a for _, a in watch.expected_.values()}, key=str)
        node = self.node_
        coord = (Atom(old.name), Atom("overload_coord"))
        await node.send(watch.pid_, coord, (Atom("old_pids"), old_pids))
        for i, pid in enumerate(old_pids):
            await node.send(watch.pid_, pid, (Atom("stale"), i))
        for i, pid in enumerate(catchers):
            await node.send(watch.pid_, pid, (Atom("fresh"), i))
        await asyncio.sleep(1)
        check = await _eval(new, "overload_driver:reborn_check(30000).", 40)
        print("restart: %s" % check)
        counts = dict(re.findall(r"(\w+) => (\d+)", check))
        wanted = {"old": str(len(old_pids)), "stale": "0", "fresh": str(len(catchers))}
        if any(counts.get(k) != v for k, v in wanted.items()) or not int(
            counts.get("namesakes", "0")
        ):
            problems.append("old incarnation: %s" % check)
        exchange = "overload_driver:exchange([%s], 1000)." % ", ".join(
            "'%s'" % p for p in self.pys_
        )
        result = await _eval(new, exchange, 120)
        if result != "ok":
            problems.append("exchange with the new victim: %s" % result[:2000])
        return problems


FAULT_PATTERNS = PATTERNS


@pytest.mark.asyncio
@pytest.mark.parametrize("kind", ["disconnect"])
async def test_disconnect_under_load(
    release_pair: tuple[Otp, Otp], kind: str, epmd: int, tmp_path: Path
) -> None:
    fault = Fault(kind, release_pair[1], epmd, tmp_path)
    await _run(release_pair, FAULT_PATTERNS, "small", "native", epmd, tmp_path, fault)


@pytest.mark.asyncio
async def test_kill_node_under_load(
    release_pair: tuple[Otp, Otp], epmd: int, tmp_path: Path
) -> None:
    fault = Fault("kill", release_pair[1], epmd, tmp_path)
    await _run(release_pair, FAULT_PATTERNS, "small", "native", epmd, tmp_path, fault)


@pytest.mark.asyncio
@pytest.mark.parametrize("length", ["short", "long"])
async def test_suspend_node_under_load(
    release_pair: tuple[Otp, Otp], length: str, epmd: int, tmp_path: Path
) -> None:
    fault = Fault("suspend_" + length, release_pair[1], epmd, tmp_path)
    await _run(release_pair, FAULT_PATTERNS, "small", "native", epmd, tmp_path, fault)


@pytest.mark.asyncio
async def test_restart_node_new_creation(
    release_pair: tuple[Otp, Otp], epmd: int, tmp_path: Path
) -> None:
    fault = Fault("restart", release_pair[1], epmd, tmp_path)
    await _run(release_pair, FAULT_PATTERNS, "small", "native", epmd, tmp_path, fault)
