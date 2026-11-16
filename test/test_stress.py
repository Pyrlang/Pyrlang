"""Correctness under load (plan step PYRL-22).

Topology of every test: the Python EPMD on a private port; three BEAM
nodes started with ``+S N:N`` (``N = min(4, cpu_count)``, at least 2) and
``net_ticktime`` 8, one on the oldest and two on the newest release of the
pair; the Pyrlang node of this pytest process; a second Pyrlang node in
its own OS process (``stress/py_peer.py``, native or Python codec). All
five nodes form a full mesh.

``stress/stress_driver.erl`` runs the traffic on each BEAM node and judges
what comes back; the Pyrlang nodes run ``stress/stress_procs.py``, driven
only by Erlang's messages. A test fails on any lost, duplicated, reordered
or altered message, unanswered call, missing or extra 'DOWN', leftover
link or monitor, ``nodedown``, ERROR record of a ``pyrlang`` logger or
call to the event loop's exception handler.

Deselected unless ``-m`` names ``stress``. Knobs: ``PYRLANG_STRESS_SECONDS``
(default 60), ``PYRLANG_STRESS_SCALE`` (default 1), ``PYRLANG_STRESS_SEED``
(default random; printed, and part of every failure message).
"""

import asyncio
import json
import logging
import os
import random
import subprocess
import sys
from collections.abc import AsyncIterator, Iterator
from contextlib import asynccontextmanager
from pathlib import Path
from typing import Any

import pytest
from conftest import (
    COOKIE,
    ERL_SOURCES,
    RELEASES,
    TIMEOUT,
    ErlNode,
    Mailbox,
    Otp,
    OtpRelease,
    prepare_release,
    python_epmd,
    started_node,
    unique_name,
)
from term import Atom, codec

STRESS_DIR = Path(__file__).parent / "stress"
sys.path.insert(0, str(STRESS_DIR))
import stress_procs  # noqa: E402  (lives in STRESS_DIR)

pytestmark = [pytest.mark.erlang, pytest.mark.stress]

SECONDS = int(os.environ.get("PYRLANG_STRESS_SECONDS", "60"))
SCALE = int(os.environ.get("PYRLANG_STRESS_SCALE", "1"))
SEED = int(os.environ.get("PYRLANG_STRESS_SEED") or random.randrange(1 << 31))

# Schedulers per BEAM node.
SCHEDULERS = max(2, min(4, os.cpu_count() or 2))

# Every node of a test uses this net tick time (seconds).
NET_TICKTIME = 8

# A scheduler counts as busy above this utilisation.
BUSY = 0.02

PATTERNS = ["fan_in", "fan_out", "relay", "calls", "signals"]

# Seconds the BEAM nodes may need after the traffic stops: echoes, acks and
# calls still in flight (30 s each at most), then the reports.
DRAIN = 240


def _pairs() -> list[tuple[OtpRelease, OtpRelease]]:
    """Release pairs to test: the oldest and the newest of the matrix."""
    return [(RELEASES[0], RELEASES[-1])]


PAIRS = _pairs()


@pytest.fixture(scope="session")
def _prepared() -> dict[str, Otp]:
    """Releases compiled for the stress tests so far, by label."""
    return {}


@pytest.fixture(
    scope="session", params=PAIRS, ids=["%s-%s" % (a.label, b.label) for a, b in PAIRS]
)
def release_pair(
    request: pytest.FixtureRequest,
    tmp_path_factory: pytest.TempPathFactory,
    _prepared: dict[str, Otp],
) -> tuple[Otp, Otp]:
    """The oldest and the newest release, each with py_eval,
    stress_driver and overload_driver compiled."""
    sources = ERL_SOURCES + [
        STRESS_DIR / "stress_driver.erl",
        STRESS_DIR / "overload_driver.erl",
    ]
    pair = []
    for release in request.param:
        if release.label not in _prepared:
            beam_dir = tmp_path_factory.mktemp("stress-beam-%s" % release.label)
            _prepared[release.label] = prepare_release(release, beam_dir, sources)
        pair.append(_prepared[release.label])
    return pair[0], pair[1]


def _seeded(text: str) -> str:
    return "%s (PYRLANG_STRESS_SEED=%d)" % (text, SEED)


# Collects ERROR records of the pyrlang loggers.
class _Errors(logging.Handler):
    def __init__(self) -> None:
        super().__init__(level=logging.ERROR)
        self.messages_: list[str] = []

    def emit(self, record: logging.LogRecord) -> None:
        self.messages_.append("%s: %s" % (record.name, record.getMessage()[:500]))


@asynccontextmanager
async def _watched_loop() -> AsyncIterator[tuple[list[str], list[str]]]:
    """ERROR records of the pyrlang loggers and calls to the loop's
    exception handler while the block runs."""
    loop = asyncio.get_running_loop()
    loop_errors: list[str] = []
    errors = _Errors()

    def on_exception(_loop: asyncio.AbstractEventLoop, context: dict[str, Any]) -> None:
        loop_errors.append("%s %r" % (context.get("message"), context.get("exception")))

    old_handler = loop.get_exception_handler()
    loop.set_exception_handler(on_exception)
    logging.getLogger("pyrlang").addHandler(errors)
    try:
        yield errors.messages_, loop_errors
    finally:
        logging.getLogger("pyrlang").removeHandler(errors)
        loop.set_exception_handler(old_handler)


# The second Pyrlang node, in its own OS process.
class PyPeer:
    def __init__(self, epmd_port: int, peer_codec: str, log_path: Path) -> None:
        self.name = unique_name("pypeer")
        self.log_path_ = log_path
        self.log_ = open(log_path, "w", encoding="utf-8")
        self.proc_ = subprocess.Popen(
            [sys.executable, str(STRESS_DIR / "py_peer.py")]
            + ["--name", self.name, "--cookie", COOKIE, "--seed", str(SEED)]
            + ["--codec", peer_codec, "--net-ticktime", str(NET_TICKTIME)],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=self.log_,
            text=True,
            encoding="utf-8",
            env=dict(os.environ, ERL_EPMD_PORT=str(epmd_port)),
        )

    def _line(self, prefix: str) -> str:
        assert self.proc_.stdout is not None
        for line in self.proc_.stdout:
            if line.startswith(prefix):
                return line[len(prefix) :].strip()
        raise RuntimeError("py_peer ended without %r; log: %s" % (prefix, self.log()))

    async def ready(self) -> None:
        await asyncio.wait_for(asyncio.to_thread(self._line, "READY "), TIMEOUT)

    async def blocks(self) -> int:
        """The memory blocks its Python has allocated."""
        assert self.proc_.stdin is not None
        self.proc_.stdin.write("blocks\n")
        self.proc_.stdin.flush()
        line = await asyncio.wait_for(asyncio.to_thread(self._line, "BLOCKS "), TIMEOUT)
        return int(line)

    async def stop(self) -> dict[str, Any]:
        """Close its input; its report."""
        assert self.proc_.stdin is not None
        self.proc_.stdin.close()
        text = await asyncio.wait_for(asyncio.to_thread(self._line, "REPORT "), TIMEOUT)
        await asyncio.to_thread(self.proc_.wait, TIMEOUT)
        report: dict[str, Any] = json.loads(text)
        return report

    def log(self) -> str:
        self.log_.flush()
        return self.log_path_.read_text(encoding="utf-8")[-4000:]

    def kill(self) -> None:
        if self.proc_.poll() is None:
            self.proc_.kill()
            self.proc_.wait()
        self.log_.close()


def _plain(value: Any) -> Any:
    """A decoded summary with atoms as plain strings."""
    if isinstance(value, Atom):
        return str(value)
    if isinstance(value, dict):
        return {_plain(k): _plain(v) for k, v in value.items()}
    if isinstance(value, tuple):
        return tuple(_plain(v) for v in value)
    if isinstance(value, list):
        return [_plain(v) for v in value]
    return value


def _erl_config(
    patterns: list[str],
    payloads: str,
    beams: list[tuple[str, int]],
    pys: list[str],
) -> str:
    return (
        "#{seed => %d, scale => %d, seconds => %d, patterns => [%s], "
        "payloads => %s, beams => [%s], pys => [%s]}"
        % (
            SEED,
            SCALE,
            SECONDS,
            ", ".join(patterns),
            payloads,
            ", ".join("{'%s', %d}" % b for b in beams),
            ", ".join("'%s'" % p for p in pys),
        )
    )


async def _eval_all(beams: list[ErlNode], expr: str, timeout: float) -> list[str]:
    return list(
        await asyncio.gather(*(asyncio.to_thread(b.eval, expr, timeout) for b in beams))
    )


# What a test adds to a stress run (test_overload.py: a node that a fault
# hits while the patterns run). The base class adds nothing.
class Extra:
    async def setup(self, node: Any, peer: PyPeer) -> None:
        """After the mesh is connected, before the traffic starts."""

    async def run(self) -> list[str]:
        """Runs while the traffic does; the problems it found."""
        return []

    def expected_error(self, text: str) -> bool:
        """An ERROR record of a Pyrlang node that is not a problem."""
        return False

    def stop(self) -> None:
        """Whatever happened, stop what setup started."""


@pytest.fixture
def epmd(monkeypatch: pytest.MonkeyPatch) -> Iterator[int]:
    """The Python EPMD on a private port; ``ERL_EPMD_PORT`` is set to it."""
    with python_epmd() as port:
        monkeypatch.setenv("ERL_EPMD_PORT", str(port))
        yield port


async def _run(
    pair: tuple[Otp, Otp],
    patterns: list[str],
    payloads: str,
    peer_codec: str,
    epmd_port: int,
    tmp_path: Path,
    extra: Extra = Extra(),
) -> list[dict[str, Any]]:
    """Run the patterns on the five-node mesh; the BEAM nodes' summaries.
    Fails on anything wrong. ``extra`` runs alongside."""
    print("PYRLANG_STRESS_SEED=%d" % SEED)
    oldest, newest = pair
    args = (
        "+S",
        "%d:%d" % (SCHEDULERS, SCHEDULERS),
        "-kernel",
        "net_ticktime",
        str(NET_TICKTIME),
    )
    beams: list[ErlNode] = []
    peer = PyPeer(epmd_port, peer_codec, tmp_path / "py_peer.log")
    problems: list[str] = []
    try:
        async with _watched_loop() as (py_errors, loop_errors):
            async with started_node(epmd_port, net_ticktime=NET_TICKTIME) as node:
                own_codec = codec.co_impl.__name__.rsplit(".", 1)[1]
                stress_procs.install(node, SEED, own_codec, watch=True)
                await peer.ready()
                for otp in (oldest, newest, newest):
                    beams.append(ErlNode(otp, epmd_port, args=args))
                names = await _eval_all(beams, "node().", TIMEOUT)
                assert names == ["'%s'" % b.name for b in beams]
                await _mesh(node, peer, beams)
                await extra.setup(node, peer)
                releases = [
                    (b.name, o.major) for b, o in zip(beams, (oldest, newest, newest))
                ]
                config = _erl_config(
                    patterns, payloads, releases, [node.node_name_, peer.name]
                )
                # The loop must keep running: the drivers talk to this node.
                setup = "stress_driver:setup(%s)." % config
                assert await _eval_all(beams, setup, 90) == ["ok"] * 3, _seeded(
                    "setup failed: %s" % [b.log() for b in beams]
                )
                assert (
                    await _eval_all(beams, "stress_driver:go().", TIMEOUT) == ["ok"] * 3
                )
                extra_task = asyncio.get_running_loop().create_task(extra.run())
                wait_ms = (SECONDS + DRAIN) * 1000
                done = await _eval_all(
                    beams, "stress_driver:wait_done(%d)." % wait_ms, wait_ms / 1000 + 30
                )
                assert done == ["ok"] * 3, _seeded("wait_done: %s" % done)
                problems += await extra_task
                paths = [tmp_path / ("beam%d.etf" % i) for i in range(3)]
                collected = await asyncio.gather(
                    *(
                        asyncio.to_thread(
                            b.eval,
                            'stress_driver:collect(60000, "%s").' % p.as_posix(),
                            TIMEOUT + 80,
                        )
                        for b, p in zip(beams, paths)
                    )
                )
                assert list(collected) == ["ok"] * 3, _seeded("collect: %s" % collected)
                report = await peer.stop()
            problems += [
                "pytest node: %s" % e for e in py_errors if not extra.expected_error(e)
            ]
            problems += ["pytest node loop: %s" % e for e in loop_errors]
        problems += [
            "py_peer: %s" % e for e in report["errors"] if not extra.expected_error(e)
        ]
        problems += ["py_peer loop: %s" % e for e in report["loop_errors"]]
        if report["codec"] != "term.%s_codec_impl" % (
            "py" if peer_codec == "python" else "native"
        ):
            problems.append(
                "py_peer codec is %s, not %s" % (report["codec"], peer_codec)
            )
        summaries = [_plain(codec.binary_to_term(p.read_bytes())[0]) for p in paths]
        problems += _check(summaries, patterns)
        _write_summary(
            tmp_path / "summary.json", summaries, patterns, own_codec, peer_codec
        )
        logs = "\n".join("%s:\n%s" % (b.name, b.log()[-2000:]) for b in beams)
        assert not problems, _seeded(
            "%d problems:\n%s\nBEAM logs:\n%s"
            % (len(problems), "\n".join(problems[:60]), logs)
        )
        return summaries
    finally:
        extra.stop()
        for b in beams:
            b.stop()
        peer.kill()


async def _mesh(node: Any, peer: PyPeer, beams: list[ErlNode]) -> None:
    """Connect all five nodes: Pyrlang to Pyrlang first, then every BEAM
    node to everyone."""
    box = Mailbox()
    await node.send(
        box.pid_, (Atom(peer.name), Atom("stress_ctl")), (Atom("hello"), box.pid_)
    )
    reply = await asyncio.wait_for(box.messages_.get(), TIMEOUT)
    assert reply == (Atom("hello"), Atom(peer.name))
    box.exit(Atom("normal"))
    everyone = [node.node_name_, peer.name] + [b.name for b in beams]
    for b in beams:
        others = ", ".join("'%s'" % n for n in everyone if n != b.name)
        result = await asyncio.to_thread(
            b.eval, "lists:usort([net_adm:ping(N) || N <- [%s]])." % others
        )
        assert result == "[pong]", b.log()
    for b in beams:
        count = await asyncio.to_thread(b.eval, "length(nodes()).")
        assert count == "4", b.log()


def _check(summaries: list[dict[str, Any]], patterns: list[str]) -> list[str]:
    """Everything that went wrong, one line each."""
    problems: list[str] = []
    recv_streams: dict[Any, dict[str, Any]] = {}
    for s in summaries:
        recv_streams.update(s["relay_recv"]["streams"])
    for s in summaries:
        where = "%s (OTP %s)" % (s["node"], s["release"])

        def bad(what: str, value: Any) -> None:
            problems.append("%s: %s: %r" % (where, what, value))

        if s["nodedown"]:
            bad("nodedown", s["nodedown"])
        if s["stuck_workers"]:
            bad("workers that never ended", s["stuck_workers"])
        for crash in s["crashed"]:
            bad("worker crashed", crash)
        if s["leftovers"]:
            bad("links or monitors left over", s["leftovers"][:10])
        for py, state in s["py_state"]:
            if state == "no_answer":
                bad("no state from", py)
                continue
            left = {k: v for k, v in state.items() if v}
            if left:
                bad("left over on %s" % py, left)
        if "fan_in" in patterns:
            f = s["fan_in"]
            for key in ("lost", "dup", "reordered", "altered", "timeouts"):
                if f.get(key):
                    bad("fan_in %s" % key, f[key])
            if not f.get("sent") or f["sent"] != f["received"]:
                bad("fan_in sent/received", (f.get("sent"), f.get("received")))
        if "relay" in patterns:
            if s["relay_recv"]["junk"]:
                bad("relay sinks got junk", s["relay_recv"]["junk"])
            if not s["relay_sent"]:
                bad("relay", "no streams sent")
            for r in s["relay_sent"]:
                got = recv_streams.get(r["tag"])
                if got is None:
                    bad("relay stream never arrived", r["tag"])
                    continue
                wrong = {
                    k: got[k] for k in ("lost", "dup", "reordered", "altered") if got[k]
                }
                if got["last"] != r["last"] or got["count"] != r["last"]:
                    wrong["sent/count/last"] = (r["last"], got["count"], got["last"])
                if not (got["eos"] and r["eos_acked"]) or r["unacked"] or r["timeout"]:
                    wrong["end"] = (
                        got["eos"],
                        r["eos_acked"],
                        r["unacked"],
                        r["timeout"],
                    )
                if wrong:
                    bad("relay stream %r" % (r["tag"],), wrong)
        if "fan_out" in patterns:
            f = s["fan_out"]
            if f["reports"] != 2 or not f["streams"]:
                bad("fan_out reports/streams", (f["reports"], f["streams"]))
            for key in (
                "lost",
                "no_eos",
                "dup",
                "reordered",
                "altered",
                "junk",
                "unexpected",
            ):
                if f[key]:
                    bad("fan_out %s" % key, f[key])
        if "calls" in patterns:
            c = s["calls"]
            if not c.get("calls") or c.get("ok") != c["calls"]:
                bad("gen_server calls", c)
            if len(s["rpc"]) != 2:
                bad("rpc reports", s["rpc"])
            for py, counts in s["rpc"]:
                if not counts["calls"] or counts["ok"] != counts["calls"]:
                    bad("rpc from %s" % py, counts)
        if "signals" in patterns:
            g = s["signals"]
            if not g.get("runs") or g.get("ok") != g["runs"]:
                bad("signal churn", {k: g.get(k) for k in ("runs", "ok", "nerrors")})
            for e in g.get("errors", [])[:10]:
                bad("signal churn error", e)
        if set(patterns) == set(PATTERNS):
            busy = [u for u in s["sched_util"] if u >= BUSY]
            if len(busy) < 2:
                bad("fewer than 2 busy schedulers", s["sched_util"])
    return problems


def _write_summary(
    path: Path,
    summaries: list[dict[str, Any]],
    patterns: list[str],
    own_codec: str,
    peer_codec: str,
) -> None:
    """Throughput and latency per BEAM node, as JSON."""
    rows = []
    for s in summaries:
        seconds = s["elapsed_ms"] / 1000.0
        f = s.get("fan_in", {})
        msgs = f.get("sent", 0) + f.get("received", 0)
        msgs += sum(r["sent"] for r in s["relay_sent"])
        msgs += s["fan_out"]["received"]
        msgs += 2 * s.get("calls", {}).get("calls", 0)
        msgs += 2 * sum(c["calls"] for _, c in s["rpc"])
        mbytes = (
            2 * f.get("bytes", 0) + sum(r["bytes"] for r in s["relay_sent"])
        ) / 1e6
        rows.append(
            {
                "node": s["node"],
                "release": s["release"],
                "seconds": seconds,
                "msgs_per_s": round(msgs / seconds),
                "mb_per_s": round(mbytes / seconds, 2),
                "echo_p50_us": f.get("lat", {}).get("p50_us"),
                "echo_p99_us": f.get("lat", {}).get("p99_us"),
                "relay_p50_us": s["relay_lat"].get("p50_us"),
                "relay_p99_us": s["relay_lat"].get("p99_us"),
                "sched_util": [round(u, 3) for u in s["sched_util"]],
            }
        )
    out = {
        "seed": SEED,
        "seconds": SECONDS,
        "scale": SCALE,
        "patterns": patterns,
        "codec": {"pytest_node": own_codec, "py_peer": peer_codec},
        "beams": rows,
    }
    path.write_text(json.dumps(out, indent=2), encoding="utf-8")
    print(json.dumps(out))


@pytest.mark.asyncio
@pytest.mark.parametrize("peer_codec", ["native", "python"])
async def test_stress_mesh(
    release_pair: tuple[Otp, Otp], peer_codec: str, epmd: int, tmp_path: Path
) -> None:
    """All patterns at once, with the full payload mix."""
    await _run(release_pair, PATTERNS, "full", peer_codec, epmd, tmp_path)


@pytest.mark.asyncio
@pytest.mark.parametrize("pattern", PATTERNS)
async def test_stress_pattern(
    release_pair: tuple[Otp, Otp], pattern: str, epmd: int, tmp_path: Path
) -> None:
    """One pattern alone, with small payloads, so a failure names it."""
    await _run(release_pair, [pattern], "small", "native", epmd, tmp_path)


@pytest.mark.asyncio
async def test_stress_payload_mix(
    release_pair: tuple[Otp, Otp], epmd: int, tmp_path: Path
) -> None:
    """Pattern 6: the full payload mix (up to 8 MB, 1000 levels deep)
    through echo and relays."""
    await _run(release_pair, ["fan_in", "relay"], "full", "native", epmd, tmp_path)
