"""Fixtures for interop tests against real Erlang/OTP nodes (plan step PYRL-01).

- ``otp``: one Erlang/OTP release, parametrized over the test matrix. In WSL
  the matrix comes from ``tools/otp-matrix.sh`` in the workspace root, and a
  release missing there fails the tests that need it (a green run means the
  whole matrix ran). ``PYRLANG_OTP_BINS="25=/path/bin 26=/path/bin"``
  overrides the matrix anywhere. Elsewhere the ``erl`` on ``PATH`` is the only
  release, and without one the tests skip.
- ``epmd_port``: OTP's ``epmd`` of that release on a free port, exported as
  ``ERL_EPMD_PORT`` (which ``erl`` and Pyrlang's EPMD client read).
- ``erl_node``: a distributed ``erl`` node that evaluates expressions sent
  by the test (``ErlNode.eval``) and returns the printed result.
- ``py_node``: a Pyrlang ``Node`` in the test's event loop, registered in
  that EPMD.

Every process a fixture starts is stopped by the same fixture.
"""

import asyncio
import contextlib
import itertools
import os
import platform
import queue
import shutil
import socket
import subprocess
import threading
import time
from collections.abc import AsyncIterator, Iterator
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import pytest
import pytest_asyncio
from term import Atom, Pid

from pyrlang.node import Node
from pyrlang.process import Process

# The workspace root holds tools/otp-matrix.sh; this repository is one level down.
MATRIX_SCRIPT = Path(__file__).resolve().parents[2] / "tools" / "otp-matrix.sh"
# Erlang modules the tests' nodes load (py_eval, py_interop, ...).
ERL_SOURCES = sorted((Path(__file__).parent / "erl").glob("*.erl"))

# Cookie shared by every node of a test.
COOKIE = "PYRLANG_TEST_COOKIE"

# Seconds to wait for a node, EPMD or an evaluated expression.
TIMEOUT = 20.0

# Values of --epmd / PYRLANG_TEST_EPMD: the EPMD the interop tests run on.
EPMD_KINDS = ("otp", "python")

# Unique node names within this pytest process.
_names = itertools.count()


def unique_name(prefix: str) -> str:
    """A node name no other test of this run uses: ``<prefix><pid>_<n>@127.0.0.1``."""
    return "%s%d_%d@127.0.0.1" % (prefix, os.getpid(), next(_names))


def _in_wsl() -> bool:
    return "microsoft" in platform.release().lower() or "WSL_DISTRO_NAME" in os.environ


IN_WSL = _in_wsl()


# One Erlang/OTP release of the test matrix.
@dataclass(frozen=True)
class OtpRelease:
    label: str  # the test id: major release ("27"), or "path"
    bin_dir: Path | None  # holds erl, erlc, epmd; None if unusable
    problem: str = ""  # why bin_dir is None


def _from_env(value: str) -> list[OtpRelease]:
    releases = []
    for pair in value.replace(",", " ").split():
        label, _, path = pair.partition("=")
        releases.append(OtpRelease(label, Path(path)))
    return releases


def _from_matrix_script() -> list[OtpRelease]:
    try:
        proc = subprocess.run(
            ["bash", "-lc", str(MATRIX_SCRIPT)],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except (OSError, subprocess.TimeoutExpired) as e:
        return [OtpRelease("matrix", None, "%s failed: %s" % (MATRIX_SCRIPT, e))]
    releases = []
    for line in proc.stdout.splitlines():
        label, _, path = line.partition("\t")
        releases.append(OtpRelease(label, Path(path)))
    for line in proc.stderr.splitlines():
        if "is not installed" in line:
            # "otp-matrix: erlang 26.2.5.21 is not installed (...)"
            version = line.split()[2]
            releases.append(OtpRelease(version.split(".")[0], None, line))
    if not releases:
        releases.append(OtpRelease("matrix", None, "no output: " + proc.stderr))
    return releases


def _discover() -> list[OtpRelease]:
    env = os.environ.get("PYRLANG_OTP_BINS")
    if env:
        return _from_env(env)
    if IN_WSL:
        if not MATRIX_SCRIPT.exists():
            return [OtpRelease("matrix", None, "%s is missing" % MATRIX_SCRIPT)]
        return _from_matrix_script()
    erl = shutil.which("erl")
    if erl is None:
        return [OtpRelease("path", None, "erl (Erlang/OTP) is not on PATH")]
    return [OtpRelease("path", Path(erl).parent)]


RELEASES = _discover()


# A usable release: where its tools are and which major release it is.
@dataclass(frozen=True)
class Otp:
    label: str
    bin_dir: Path
    major: int  # erlang:system_info(otp_release)
    beam_dir: Path  # where py_eval.beam was compiled for this release

    def tool(self, name: str) -> str:
        """Path of an OTP executable (erl, erlc, epmd) of this release.

        A Windows install keeps ``epmd`` only in ``erts-<vsn>/bin``.
        """
        dirs = [self.bin_dir] + sorted(self.bin_dir.parent.glob("erts-*/bin"))
        for d in dirs:
            for candidate in (name, name + ".exe"):
                path = d / candidate
                if path.exists():
                    return str(path)
        raise FileNotFoundError("%s not in %s" % (name, self.bin_dir))


def pytest_addoption(parser: pytest.Parser) -> None:
    """``--epmd``: which EPMD the ``epmd_port`` fixture starts."""
    parser.addoption(
        "--epmd",
        choices=EPMD_KINDS,
        default=os.environ.get("PYRLANG_TEST_EPMD", "otp"),
        help="EPMD under the interop tests: OTP's epmd of the release, or "
        "the Python EPMD server (package epmd). Default: $PYRLANG_TEST_EPMD, "
        "else otp.",
    )


def pytest_configure(config: pytest.Config) -> None:
    """A wrong ``PYRLANG_TEST_EPMD`` stops the run (argparse checks only
    what is given on the command line)."""
    kind = config.getoption("--epmd")
    if kind not in EPMD_KINDS:
        raise pytest.UsageError(
            "PYRLANG_TEST_EPMD=%s: expected one of %s" % (kind, ", ".join(EPMD_KINDS))
        )


def pytest_collection_modifyitems(
    config: pytest.Config, items: list[pytest.Item]
) -> None:
    """Tests marked ``stress`` run only when the ``-m`` expression names
    ``stress``; otherwise they are deselected, not skipped."""
    if "stress" in (config.option.markexpr or ""):
        return
    stress = [item for item in items if item.get_closest_marker("stress")]
    if stress:
        config.hook.pytest_deselected(items=stress)
        items[:] = [item for item in items if not item.get_closest_marker("stress")]


# Major release of each usable OtpRelease, probed once per run.
_majors: dict[OtpRelease, int] = {}


def otp_major(release: OtpRelease) -> int:
    """``erlang:system_info(otp_release)`` of a usable release."""
    if release not in _majors:
        assert release.bin_dir is not None, release.problem
        probe = Otp(release.label, release.bin_dir, 0, release.bin_dir)
        out = subprocess.run(
            [
                probe.tool("erl"),
                "-noshell",
                "-eval",
                'io:format("~s", [erlang:system_info(otp_release)]), halt().',
            ],
            capture_output=True,
            text=True,
            timeout=TIMEOUT,
            stdin=subprocess.DEVNULL,
        )
        _majors[release] = int(out.stdout.strip())
    return _majors[release]


def _outside_range(marker: pytest.Mark, major: int) -> str:
    """Why a release is outside the range of an ``otp`` marker; "" if it
    is inside."""
    unknown = set(marker.kwargs) - {"min", "max", "reason"}
    if marker.args or unknown:
        pytest.fail("otp marker takes min=, max= and reason= only: %s" % (marker,))
    low: int | None = marker.kwargs.get("min")
    high: int | None = marker.kwargs.get("max")
    if (low is None or major >= low) and (high is None or major <= high):
        return ""
    if low is not None and high is not None:
        needs = "needs OTP %d..%d" % (low, high)
    elif low is not None:
        needs = "needs OTP >= %d" % low
    else:
        needs = "needs OTP <= %d" % high
    feature: str | None = marker.kwargs.get("reason")
    return "%s: %s" % (feature, needs) if feature else needs


@pytest.hookimpl(tryfirst=True)
def pytest_runtest_setup(item: pytest.Item) -> None:
    """The one place a version range is enforced: a test marked
    ``@pytest.mark.otp(min=28, max=29, reason="feature")`` is skipped for a
    release outside the range, before any of its fixtures starts a process.
    The release is the test's ``otp`` parameter (on ``PATH`` outside the
    matrix)."""
    marker = item.get_closest_marker("otp")
    if marker is None:
        return
    callspec = getattr(item, "callspec", None)
    release = callspec.params.get("otp") if callspec is not None else None
    if not isinstance(release, OtpRelease):
        pytest.fail("the otp marker needs a test that uses the otp fixture")
    if release.bin_dir is None:
        return  # the otp fixture fails or skips with the release's problem
    reason = _outside_range(marker, otp_major(release))
    if reason:
        pytest.skip(reason)


@pytest.fixture(scope="session", params=RELEASES, ids=[r.label for r in RELEASES])
def otp(
    request: pytest.FixtureRequest, tmp_path_factory: pytest.TempPathFactory
) -> Otp:
    """One Erlang/OTP release of the matrix (see the module docstring)."""
    release: OtpRelease = request.param
    beam_dir = tmp_path_factory.mktemp("beam-%s" % release.label)
    return prepare_release(release, beam_dir, ERL_SOURCES)


def prepare_release(release: OtpRelease, beam_dir: Path, sources: list[Path]) -> Otp:
    """A usable release: its major version probed, ``sources`` compiled into
    ``beam_dir`` with its ``erlc``. Fails (in WSL or with
    ``PYRLANG_OTP_BINS``) or skips if the release is unusable."""
    if release.bin_dir is None:
        if IN_WSL or os.environ.get("PYRLANG_OTP_BINS"):
            pytest.fail(
                "OTP release %s unusable: %s" % (release.label, release.problem)
            )
        pytest.skip(release.problem)
    otp = Otp(release.label, release.bin_dir, otp_major(release), beam_dir)
    subprocess.run(
        [otp.tool("erlc"), "-o", str(beam_dir)] + [str(s) for s in sources],
        check=True,
        timeout=TIMEOUT,
    )
    return otp


def _free_port() -> int:
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        port: int = s.getsockname()[1]
        return port


def _wait_for_port(port: int, proc: subprocess.Popen[bytes]) -> None:
    deadline = time.monotonic() + TIMEOUT
    while time.monotonic() < deadline:
        if proc.poll() is not None:
            raise RuntimeError("epmd exited with %s" % proc.returncode)
        try:
            with socket.create_connection(("127.0.0.1", port), timeout=1):
                return
        except OSError:
            time.sleep(0.05)
    raise TimeoutError("epmd did not listen on port %d" % port)


def _stop(proc: subprocess.Popen[bytes] | subprocess.Popen[str]) -> None:
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait()


@contextlib.contextmanager
def otp_epmd(otp: Otp) -> Iterator[int]:
    """A private OTP ``epmd`` of that release; gives its port."""
    port = _free_port()
    proc = subprocess.Popen(
        [otp.tool("epmd"), "-port", str(port)],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        _wait_for_port(port, proc)
        yield port
    finally:
        subprocess.run(
            [otp.tool("epmd"), "-port", str(port), "-kill"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            timeout=TIMEOUT,
        )
        _stop(proc)


@contextlib.contextmanager
def python_epmd() -> Iterator[int]:
    """The Python EPMD server (package ``epmd``, the sibling repository) on
    a free port of 127.0.0.1, in a thread with its own event loop, so that
    it answers while the test's loop is busy; gives its port."""
    try:
        from epmd import Epmd
    except ImportError as e:
        pytest.fail(
            "The Python EPMD (package epmd, a test-only dependency: the "
            "sibling repository Epmd) is not installed; "
            "pip install --no-deps -e ../Epmd: %s" % e
        )
    loop = asyncio.new_event_loop()
    thread = threading.Thread(target=loop.run_forever, daemon=True)
    thread.start()
    server = Epmd(host="127.0.0.1", port=0)
    try:
        asyncio.run_coroutine_threadsafe(server.start(), loop).result(TIMEOUT)
        yield server.port
    finally:
        asyncio.run_coroutine_threadsafe(server.stop(), loop).result(TIMEOUT)
        loop.call_soon_threadsafe(loop.stop)
        thread.join(TIMEOUT)
        loop.close()


@pytest.fixture
def epmd_port(
    otp: Otp, monkeypatch: pytest.MonkeyPatch, request: pytest.FixtureRequest
) -> Iterator[int]:
    """Port of a private EPMD; ``ERL_EPMD_PORT`` is set to it. OTP's
    ``epmd`` of the release, or with ``--epmd=python`` (or
    ``PYRLANG_TEST_EPMD=python``) the Python EPMD server: the interop tests
    are then the tests of that server."""
    python = request.config.getoption("--epmd") == "python"
    with python_epmd() if python else otp_epmd(otp) as port:
        monkeypatch.setenv("ERL_EPMD_PORT", str(port))
        yield port


# An expression evaluated by ErlNode raised; the text is the {Class, Reason}.
class ErlEvalError(Exception):
    pass


# A distributed erl process running py_eval, driven over stdin/stdout.
class ErlNode:
    _MARK = "<<<py_eval>>> "

    def __init__(
        self,
        otp: Otp,
        epmd_port: int,
        name: str | None = None,
        cookie: str = COOKIE,
        args: tuple[str, ...] = (),
    ) -> None:
        """:param name: node name; default a new unique one
        :param args: more ``erl`` arguments
        """
        self.name = unique_name("erl") if name is None else name
        env = dict(os.environ, ERL_EPMD_PORT=str(epmd_port))
        # -start_epmd false: the test's EPMD runs already, and erl must not
        # start an OTP epmd next to a Python one.
        self.proc_ = subprocess.Popen(
            [otp.tool("erl"), "-noshell", "-start_epmd", "false"]
            + ["-name", self.name, "-setcookie", cookie]
            + list(args)
            + ["-pa", str(otp.beam_dir), "-s", "py_eval", "main"],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            env=env,
        )
        self.replies_: queue.Queue[str | None] = queue.Queue()
        self.log_: list[str] = []  # stdout lines that are not replies
        threading.Thread(target=self._read, daemon=True).start()

    def _read(self) -> None:
        assert self.proc_.stdout is not None
        for line in self.proc_.stdout:
            if line.startswith(self._MARK):
                self.replies_.put(line[len(self._MARK) :].rstrip("\n"))
            else:
                self.log_.append(line.rstrip("\n"))
        self.replies_.put(None)

    def eval(self, expr: str, timeout: float = TIMEOUT) -> str:
        """Evaluate ``expr`` (one line, ending in ``.``); its result as ``~0tp``.

        :raises ErlEvalError: the expression raised
        """
        assert self.proc_.stdin is not None
        self.proc_.stdin.write(expr.replace("\n", " ") + "\n")
        self.proc_.stdin.flush()
        try:
            reply = self.replies_.get(timeout=timeout)
        except queue.Empty:
            raise TimeoutError("erl did not answer %r; log: %s" % (expr, self.log()))
        if reply is None:
            raise RuntimeError("erl exited; log: %s" % self.log())
        status, _, text = reply.partition(" ")
        if status != "ok":
            raise ErlEvalError(text)
        return text

    def log(self) -> str:
        """What the node printed besides replies (logger reports)."""
        return "\n".join(self.log_)

    def stop(self) -> None:
        if self.proc_.stdin is not None and not self.proc_.stdin.closed:
            self.proc_.stdin.close()  # py_eval halts at end of input
        try:
            self.proc_.wait(timeout=TIMEOUT)
        except subprocess.TimeoutExpired:
            _stop(self.proc_)


@pytest.fixture
def erl_node(otp: Otp, epmd_port: int) -> Iterator[ErlNode]:
    """A distributed ``erl`` node of the current release, ready to evaluate."""
    node = ErlNode(otp, epmd_port)
    try:
        assert node.eval("node().") == "'%s'" % node.name
        yield node
    finally:
        node.stop()


# Starts more erl nodes for a test; the fixture stops them.
class ErlNodes:
    def __init__(self, otp: Otp, epmd_port: int) -> None:
        self.otp_ = otp
        self.epmd_port_ = epmd_port
        self.nodes_: list[ErlNode] = []

    def start(
        self,
        name: str | None = None,
        cookie: str = COOKIE,
        args: tuple[str, ...] = (),
    ) -> ErlNode:
        """A started node that answered its first evaluation."""
        node = ErlNode(self.otp_, self.epmd_port_, name, cookie, args)
        self.nodes_.append(node)
        assert node.eval("node().") == "'%s'" % node.name, node.log()
        return node


@pytest.fixture
def erl_nodes(otp: Otp, epmd_port: int) -> Iterator[ErlNodes]:
    """A factory for ``erl`` nodes with a chosen name, cookie or arguments."""
    nodes = ErlNodes(otp, epmd_port)
    try:
        yield nodes
    finally:
        for node in nodes.nodes_:
            node.stop()


@contextlib.asynccontextmanager
async def started_node(epmd_port: int, **node_args: Any) -> AsyncIterator[Node]:
    """A Pyrlang node (``Node(**node_args)``, cookie ``COOKIE`` by default)
    in the running loop, registered in the EPMD at ``epmd_port``."""
    name = unique_name("py")
    node_args.setdefault("cookie", COOKIE)
    node = Node(node_name=name, **node_args)
    try:
        await asyncio.wait_for(node.wait_started(), TIMEOUT)
        yield node
    finally:
        node.destroy()


@pytest_asyncio.fixture
async def py_node(
    epmd_port: int, request: pytest.FixtureRequest
) -> AsyncIterator[Node]:
    """A Pyrlang node in the test's loop, registered in the private EPMD.

    Its cookie is ``COOKIE``, or the value given through
    ``@pytest.mark.parametrize("py_node", [cookie], indirect=True)``.
    """
    async with started_node(epmd_port, cookie=getattr(request, "param", COOKIE)) as n:
        yield n


# A Pyrlang process whose messages a test can await.
class Mailbox(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.messages_: asyncio.Queue[Any] = asyncio.Queue()

    def handle_one_inbox_message(self, msg: Any) -> None:
        self.messages_.put_nowait(msg)


# A passive process that records each message with its sender.
class SenderBox(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.got_: asyncio.Queue[tuple[Pid | None, Any]] = asyncio.Queue()

    def handle_message_from(self, sender: Pid | None, msg: Any) -> None:
        self.got_.put_nowait((sender, msg))

    async def next(self) -> tuple[Pid | None, Any]:
        return await asyncio.wait_for(self.got_.get(), TIMEOUT)


# Erlang: run Expr with a seq_trace token set, then clear it.
TRACED = (
    "seq_trace:set_token(label, 17), seq_trace:set_token(send, true), "
    "%s, seq_trace:set_token([]), ok."
)

# The logger that reports each incoming control message at DEBUG; a test
# that reads them sets ``caplog.set_level(logging.DEBUG, logger=DIST_LOGGER)``.
DIST_LOGGER = "pyrlang.dist_proto.base_dist_protocol"


def control_messages(caplog: pytest.LogCaptureFixture) -> list[tuple[Any, ...]]:
    """The control tuples of the messages the node received, in order, as it
    logged them at DEBUG: which form of a signal a peer chose is visible
    nowhere else."""
    found = []
    for record in caplog.records:
        if record.msg == "Dist msg_t=%s; ctrl_t=%s" and record.args:
            found.append(record.args[1])  # type: ignore[index]  # (msg, control)
    return found


# Registered as `echo`: answers {From, Term} with {echo, Term}.
class Echo(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.get_node().register_name(self, Atom("echo"))

    def handle_one_inbox_message(self, msg: Any) -> None:
        sender, term = msg
        self.get_node().send_nowait(
            sender=self.pid_, receiver=sender, message=(Atom("echo"), term)
        )


# Erlang: the next trapped exit as {Pid, Reason}, or `none` after a moment.
NEXT_EXIT = "receive {'EXIT', P_, R_} -> {P_, R_} after %d -> none end."


async def eventually(check: Any, what: str) -> None:
    """Wait until ``check()`` is true."""
    deadline = asyncio.get_running_loop().time() + TIMEOUT
    while not check():
        assert asyncio.get_running_loop().time() < deadline, what
        await asyncio.sleep(0.02)


# The two ends of a test: a Python process and the Erlang process that
# evaluates (it traps exits), each knowing the other's pid.
class Pair:
    def __init__(self, node: Node, erl_node: ErlNode) -> None:
        self.node = node
        self.erl = erl_node
        self.proc = Process(passive=True)
        self.down: Mailbox = Mailbox()  # gets the DOWN message of proc
        self.inbox: Mailbox = Mailbox()  # registered as `meet`
        self.erl_pid: Pid = self.proc.pid_  # replaced in meet()

    async def erl_pid_of(self, expr: str) -> Pid:
        """The pid an Erlang expression (a bound variable) evaluates to."""
        await self.eval("{meet, '%s'} ! %s, ok." % (self.node.node_name_, expr))
        pid: Pid = await asyncio.wait_for(self.inbox.messages_.get(), TIMEOUT)
        return pid

    async def meet(self) -> None:
        """Connect the nodes and exchange the pids: Erlang binds ``Py``."""
        self.node.register_name(self.inbox, Atom("meet"))
        self.node.monitor_process(origin_pid=self.down.pid_, target=self.proc.pid_)
        ping = await self.eval("net_adm:ping('%s')." % self.node.node_name_)
        assert ping == "pong", self.erl.log()
        await self.eval("process_flag(trap_exit, true).")
        self.erl_pid = await self.erl_pid_of("self()")
        await self.node.send(sender=None, receiver=self.erl_pid, message=self.proc.pid_)
        await self.eval("Py = receive P0 when is_pid(P0) -> P0 after 5000 -> no end.")

    async def eval(self, expr: str) -> str:
        return await asyncio.to_thread(self.erl.eval, expr)

    async def erl_linked(self, pid_var: str = "Py") -> bool:
        """Whether the evaluating Erlang process is linked to ``pid_var``."""
        links = "lists:member(%s, element(2, process_info(self(), links)))."
        return await self.eval(links % pid_var) == "true"

    async def eval_becomes(self, expr: str, wanted: str) -> None:
        """Evaluate ``expr`` until it gives ``wanted``."""
        deadline = asyncio.get_running_loop().time() + TIMEOUT
        while await self.eval(expr) != wanted:
            assert asyncio.get_running_loop().time() < deadline, self.erl.log()
            await asyncio.sleep(0.05)

    async def erl_linked_becomes(self, wanted: bool) -> None:
        links = "lists:member(Py, element(2, process_info(self(), links)))."
        await self.eval_becomes(links, "true" if wanted else "false")

    async def py_linked_becomes(self, wanted: bool) -> None:
        await eventually(
            lambda: (self.erl_pid in self.proc.links()) == wanted,
            "Python links: %s" % self.proc.links(),
        )

    async def next_exit(self, wait_ms: int = 5000) -> str:
        """The next exit signal the Erlang process trapped, as text."""
        return await self.eval(NEXT_EXIT % wait_ms)

    async def py_exit_reason(self) -> Any:
        """The reason the Python process exited with (from its monitor)."""
        down = await asyncio.wait_for(self.down.messages_.get(), TIMEOUT)
        assert down[0] == Atom("DOWN") and down[3] == self.proc.pid_, down
        return down[4]

    def py_alive(self) -> bool:
        return self.node.where_is_process(self.proc.pid_) is not None


@pytest.fixture
def pair(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> Pair:
    return Pair(py_node, erl_node)
