"""The examples of the documentation run against real Erlang (plan step
DOCS-03): every ``examples/*.py`` and ``examples/*.erl`` that a page
includes, on every release of the matrix.

Each Python example has ``main(node_name, [peer,] cookie)``; the test plays
the Erlang shell of the example's instructions.
"""

import asyncio
import contextlib
import importlib.util
import subprocess
from collections.abc import AsyncIterator, Callable
from pathlib import Path
from types import ModuleType
from typing import Any

import pytest
from conftest import COOKIE, TIMEOUT, ErlNode, Otp, unique_name
from term import Atom

pytestmark = pytest.mark.erlang

ROOT = Path(__file__).parent.parent
EXAMPLES = ROOT / "examples"


def _load(name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, EXAMPLES / (name + ".py"))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


async def _eval(erl_node: ErlNode, expr: str) -> str:
    return await asyncio.to_thread(erl_node.eval, expr)


async def _eval_becomes(erl_node: ErlNode, expr: str, wanted: str) -> None:
    """Evaluate ``expr`` until it gives ``wanted``."""
    deadline = asyncio.get_running_loop().time() + TIMEOUT
    while (got := await _eval(erl_node, expr)) != wanted:
        assert asyncio.get_running_loop().time() < deadline, (got, erl_node.log())
        await asyncio.sleep(0.1)


@contextlib.asynccontextmanager
async def _serving(
    main: Callable[..., Any], erl_node: ErlNode, *args: str
) -> AsyncIterator[str]:
    """Run a serve-until-cancelled example as a task; gives its node name
    once the Erlang node reaches it."""
    name = unique_name("py")
    task = asyncio.create_task(main(name, *args, COOKIE))
    try:
        await _eval_becomes(erl_node, "net_adm:ping('%s')." % name, "pong")
        yield name
    finally:
        task.cancel()
        with contextlib.suppress(asyncio.CancelledError):
            await task


@pytest.mark.asyncio
async def test_e01_send_to_erlang(epmd_port: int, erl_node: ErlNode) -> None:
    assert await _eval(erl_node, "register(shell, self()).") == "true"
    await _load("e01_send_to_erlang").main(unique_name("py"), erl_node.name, COOKIE)
    got = await _eval(erl_node, "receive M -> M after 5000 -> timeout end.")
    assert got == "hello", erl_node.log()


@pytest.mark.asyncio
async def test_e02_registered_process(epmd_port: int, erl_node: ErlNode) -> None:
    async with _serving(_load("e02_registered_process").main, erl_node) as py:
        got = await _eval(
            erl_node,
            "{my_process, '%s'} ! {self(), <<\"hi\">>}, "
            "receive M -> M after 5000 -> timeout end." % py,
        )
        assert got == '{echo,<<"hi">>}', erl_node.log()
        # The rpc call of the example's description.
        got = await _eval(erl_node, "rpc:call('%s', math, sqrt, [16.0])." % py)
        assert got == "4.0", erl_node.log()


@pytest.mark.asyncio
async def test_e03_gen_server(epmd_port: int, erl_node: ErlNode) -> None:
    async with _serving(_load("e03_gen_server").main, erl_node) as py:
        got = await _eval(
            erl_node,
            "C = {counter, '%s'}, A = gen_server:call(C, {add, 5}), "
            "B = gen_server:call(C, get), gen_server:cast(C, reset), "
            "{A, B, gen_server:call(C, get)}." % py,
        )
        assert got == "{ok,5,0}", erl_node.log()


@pytest.mark.asyncio
async def test_e04_link_monitor(epmd_port: int, erl_node: ErlNode) -> None:
    setup = (
        "register(shell, self()), "
        "Sleep = fun() -> receive stop -> ok end end, "
        "Monitored = spawn(Sleep), Linked = spawn(Sleep), ok."
    )
    assert await _eval(erl_node, setup) == "ok"
    main = _load("e04_link_monitor").main
    task = asyncio.create_task(main(unique_name("py"), erl_node.name, COOKIE))
    try:
        answered = await _eval(
            erl_node,
            "receive {pids_please, Py} -> Py ! {Monitored, Linked}, ok "
            "after 10000 -> timeout end.",
        )
        assert answered == "ok", erl_node.log()
        # The link has reached Erlang before the linked process is killed.
        linked = "length(element(2, process_info(Linked, links)))."
        await _eval_becomes(erl_node, linked, "1")
        await _eval(erl_node, "exit(Monitored, kill), exit(Linked, some_reason).")
        down, reason = await asyncio.wait_for(task, TIMEOUT)
    finally:
        task.cancel()
    assert down[0] == Atom("DOWN") and down[2] == Atom("process"), down
    assert down[4] == Atom("killed"), down
    assert reason == Atom("some_reason")


@pytest.mark.asyncio
async def test_e05_spawn_from_erlang(epmd_port: int, erl_node: ErlNode) -> None:
    async with _serving(_load("e05_spawn_from_erlang").main, erl_node) as py:
        got = await _eval(
            erl_node,
            "Pid = spawn('%s', workers, doubler, [self()]), Pid ! 21, "
            "receive M -> M after 5000 -> timeout end." % py,
        )
        assert got == "42", erl_node.log()


def _run_erl(otp: Otp, epmd_port: int, beams: Path, module: str, py: str) -> str:
    """``erl -s Module start PyNode`` as the notebook pages run it."""
    done = subprocess.run(
        [otp.tool("erl"), "-noshell", "-start_epmd", "false"]
        + ["-name", unique_name("erl"), "-setcookie", COOKIE]
        + ["-pa", str(beams), "-s", module, "start", py],
        capture_output=True,
        text=True,
        timeout=4 * TIMEOUT,
        stdin=subprocess.DEVNULL,
    )
    return done.stdout + done.stderr


@pytest.mark.asyncio
@pytest.mark.parametrize("module", ["e06_notebook_calls", "e07_notebook_batch"])
async def test_notebook_examples(
    otp: Otp, epmd_port: int, erl_node: ErlNode, tmp_path: Path, module: str
) -> None:
    """The Erlang examples of the notebook page, with ``py.erl``, against a
    plain Pyrlang node."""
    sources = [ROOT / "py.erl" / "py.erl", EXAMPLES / (module + ".erl")]
    subprocess.run(
        [otp.tool("erlc"), "-o", str(tmp_path)] + [str(s) for s in sources],
        check=True,
        timeout=TIMEOUT,
    )
    async with _serving(_load("e02_registered_process").main, erl_node) as py:
        out = await asyncio.to_thread(_run_erl, otp, epmd_port, tmp_path, module, py)
    assert "Finished" in out, out
    assert "immediate) = " in out and "(retrieved) = " in out, out


def test_every_example_is_tested() -> None:
    """A new example needs a test here, and a page that includes it."""
    tested = {
        "e01_send_to_erlang.py",
        "e02_registered_process.py",
        "e03_gen_server.py",
        "e04_link_monitor.py",
        "e05_spawn_from_erlang.py",
        "e06_notebook_calls.erl",
        "e07_notebook_batch.erl",
    }
    present = {p.name for p in EXAMPLES.iterdir() if p.suffix in (".py", ".erl")}
    assert present == tested
    pages = "".join(
        p.read_text(encoding="utf-8")
        for p in (ROOT / "docs-src" / "source").glob("*.md")
    )
    assert [name for name in sorted(tested) if name not in pages] == []
