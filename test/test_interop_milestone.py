"""A live connection to every release of the matrix, OTP 26-29 included
(plan step PYRL-08, the first milestone).

Echo-server ports of ``distribution_SUITE``: Erlang sends a term to a
registered Python process, gets it back and compares with ``=:=``. Then
``rpc:call`` through ``rex``, and the scenarios of the examples e05-e07.
"""

import asyncio
from typing import Any

import pytest
from conftest import TIMEOUT, ErlNode, Mailbox, Pair, eventually
from term import Atom

from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang


# Answers {From, Term} with {echo, Term}.
class Echo(Process):
    def __init__(self) -> None:
        super().__init__(passive=True)
        self.get_node().register_name(self, Atom("echo"))

    def handle_one_inbox_message(self, msg: Any) -> None:
        sender, term = msg
        self.get_node().send_nowait(
            sender=self.pid_, receiver=sender, message=(Atom("echo"), term)
        )


async def _echo_equal(erl_node: ErlNode, py_node: Node, term_expr: str) -> str:
    """Erlang's verdict on ``Term =:= what came back`` for an expression."""
    Echo()
    expr = "T = %s, py_interop:echo('%s', echo, T) =:= T." % (
        term_expr,
        py_node.node_name_,
    )
    return await asyncio.to_thread(erl_node.eval, expr)


@pytest.mark.asyncio
async def test_ping(erl_node: ErlNode, py_node: Node) -> None:
    # From distribution_SUITE:ping (the node that exists, 1024 times)
    expr = (
        "lists:usort([net_adm:ping('%s') || _ <- lists:seq(1, 1024)])."
        % py_node.node_name_
    )
    assert await asyncio.to_thread(erl_node.eval, expr) == "[pong]", erl_node.log()


@pytest.mark.asyncio
async def test_nil_roundtrip(erl_node: ErlNode, py_node: Node) -> None:
    # From distribution_SUITE:nil_roundtrip
    assert await _echo_equal(erl_node, py_node, "[]") == "true", erl_node.log()


@pytest.mark.asyncio
async def test_ref_port_roundtrip(erl_node: ErlNode, py_node: Node) -> None:
    # From distribution_SUITE:ref_port_roundtrip, plus the sender's pid
    term = "{hd(erlang:ports()), make_ref(), self()}"
    assert await _echo_equal(erl_node, py_node, term) == "true", erl_node.log()


@pytest.mark.asyncio
@pytest.mark.parametrize("data", ["atom_data", "unicode_atom_data"])
async def test_atom_roundtrip(erl_node: ErlNode, py_node: Node, data: str) -> None:
    # From distribution_SUITE:atom_roundtrip and unicode_atom_roundtrip:
    # the data twice, then reversed (do_atom_roundtrip)
    Echo()
    node = py_node.node_name_
    expr = (
        "AD = py_interop:%s(), ok = py_interop:verify_atom_data(AD), "
        "RAD = lists:reverse(AD), "
        "{py_interop:echo('%s', echo, AD) =:= AD, "
        "py_interop:echo('%s', echo, AD) =:= AD, "
        "py_interop:echo('%s', echo, RAD) =:= RAD}." % (data, node, node, node)
    )
    result = await asyncio.to_thread(erl_node.eval, expr, 60.0)
    assert result == "{true,true,true}", erl_node.log()


@pytest.mark.asyncio
async def test_call_through_rex(erl_node: ErlNode, py_node: Node) -> None:
    """``rpc:block_call/4`` and a plain gen_server call to ``rex`` run a
    Python function and return its result."""
    node = py_node.node_name_
    expr = (
        "{rpc:block_call('%s', math, gcd, [12, 18]), "
        "gen_server:call({rex, '%s'}, "
        "{call, 'os.path', basename, [<<\"/a/b.txt\">>], group_leader()})}."
        % (node, node)
    )
    result = await asyncio.to_thread(erl_node.eval, expr)
    assert result == '{6,<<"b.txt">>}', erl_node.log()


@pytest.mark.asyncio
@pytest.mark.xfail(
    strict=True,
    reason="PYRL-15: rpc:call/4 is erpc since OTP 23 and needs spawn requests",
)
async def test_rpc_call(erl_node: ErlNode, py_node: Node) -> None:
    """Today: ``{badrpc,notsup}`` (see KNOWN-DIFFERENCES.md)."""
    expr = "rpc:call('%s', math, gcd, [12, 18])." % py_node.node_name_
    assert await asyncio.to_thread(erl_node.eval, expr) == "6", erl_node.log()


@pytest.mark.asyncio
async def test_erlang_monitors_dead_process(pair: Pair) -> None:
    """A monitor on a Python process that does not exist fires with noproc."""
    await pair.meet()
    pair.proc.exit(Atom("gone"))
    await eventually(lambda: not pair.py_alive(), "still alive")
    result = await pair.eval(
        "Ref2 = monitor(process, Py), "
        "receive {'DOWN', Ref2, process, Py, Why2} -> Why2 after 5000 -> timeout end."
    )
    assert result == "noproc", pair.erl.log()


#
# The examples as tests
#


@pytest.mark.asyncio
async def test_example5_erlang_links_and_kills(pair: Pair) -> None:
    # examples/e05_erl_link_monitor_python: link, then exit/2
    await pair.meet()
    await pair.eval("link(Py), exit(Py, example5_link_reason).")
    assert (await pair.next_exit()).endswith(",example5_link_reason}")
    assert await pair.py_exit_reason() == Atom("example5_link_reason")


@pytest.mark.asyncio
async def test_example5_erlang_monitors_and_kills(pair: Pair) -> None:
    # examples/e05_erl_link_monitor_python: monitor, then exit/2
    await pair.meet()
    result = await pair.eval(
        "Ref = monitor(process, Py), exit(Py, example5_monitor_reason), "
        "receive {'DOWN', Ref, process, Py, Why} -> Why after 5000 -> timeout end."
    )
    assert result == "example5_monitor_reason", pair.erl.log()
    # The monitor fired: demonitor has nothing left to remove.
    assert await pair.eval("demonitor(Ref, [info]).") == "false"


@pytest.mark.asyncio
async def test_example6_python_links_and_kills(pair: Pair) -> None:
    # examples/e06_py_link_erlang: link to a spawned Erlang process, exit it
    await pair.meet()
    await pair.eval("Helper = spawn_link(fun() -> receive stop -> ok end end).")
    helper = await pair.erl_pid_of("Helper")
    await pair.node.link(pair.proc.pid_, helper)
    await pair.eval_becomes(
        "lists:member(Py, element(2, process_info(Helper, links))).", "true"
    )
    pair.node.exit_process(
        sender=pair.proc.pid_, receiver=helper, reason=Atom("example6_link_exit")
    )
    # Erlang's parent sees its helper exit; the linked Python process too.
    assert (await pair.next_exit()).endswith(",example6_link_exit}")
    assert await pair.py_exit_reason() == Atom("example6_link_exit")


@pytest.mark.asyncio
async def test_example7_python_monitors_and_kills(pair: Pair) -> None:
    # examples/e07_py_monitor_erlang: monitor a spawned Erlang process, exit it
    await pair.meet()
    await pair.eval("Helper = spawn(fun() -> receive stop -> ok end end).")
    helper = await pair.erl_pid_of("Helper")
    watcher = Mailbox()
    ref = pair.node.monitor_process(origin_pid=watcher.pid_, target=helper)
    await pair.eval_becomes(
        "element(2, process_info(Helper, monitored_by)) =/= [].", "true"
    )
    pair.node.exit_process(
        sender=watcher.pid_, receiver=helper, reason=Atom("example7_monitor_exit")
    )
    down = await asyncio.wait_for(watcher.messages_.get(), TIMEOUT)
    assert down == (
        Atom("DOWN"),
        ref,
        Atom("process"),
        helper,
        Atom("example7_monitor_exit"),
    )
    await eventually(lambda: watcher.messages_.empty(), "a second DOWN")
