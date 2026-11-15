"""Spawn requests (plan step PYRL-15): Erlang spawns Python processes, and
``rpc:call``/``erpc`` run Python functions.

With real Erlang of every matrix release: ``spawn_request`` with a monitor,
``spawn_link``, an unknown function, a factory that raises, and ``rpc`` and
``erpc`` calls and casts (which are spawn requests for ``erpc:execute_call``
since OTP 23). A hand-driven peer sends what OTP will not: bad options, an
argument list that is no list or cannot be decoded (a port of
``distribution_SUITE:bad_dist_ext_spawn_request_arg_list``), the token form.
"""

import asyncio
from typing import Any

import pytest
from conftest import TIMEOUT, ErlNode, Mailbox, Pair, eventually
from raw_peer import PEER_FLAGS, FakeNode, RawPeer
from term import Atom, Pid, Reference, codec
from term.list import ImproperList

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# What erpc:cast and rpc:cast of `note` left behind.
NOTES: list[Any] = []


def note(value: Any) -> None:
    """Called from Erlang with ``erpc:cast(Py, test_spawn, note, [V])``."""
    NOTES.append(value)


# A spawnable process: tells its parent that it started, exits on request.
class Worker(Process):
    def __init__(self, parent: Pid, number: int) -> None:
        super().__init__(passive=True)
        self.get_node().send_nowait(
            sender=self.pid_,
            receiver=parent,
            message=(Atom("started"), number, self.pid_),
        )

    def handle_one_inbox_message(self, msg: Any) -> None:
        if isinstance(msg, tuple) and msg[0] == Atom("exit"):
            self.exit(msg[1])


def broken(*_args: Any) -> Process:
    raise ValueError("this factory always fails")


def _register(node: Node) -> list[Worker]:
    """Make ``test_mod:start/2`` and ``test_mod:broken/N`` spawnable; the
    list receives every worker that was started."""
    started: list[Worker] = []

    def start(parent: Pid, number: int) -> Worker:
        worker = Worker(parent, number)
        started.append(worker)
        return worker

    node.register_spawnable("test_mod", "start", start)
    node.register_spawnable("test_mod", "broken", broken)
    return started


#
# Real Erlang
#


@pytest.mark.asyncio
async def test_spawn_request_with_monitor(pair: Pair) -> None:
    """``spawn_request(..., [monitor])`` yields a pid and later a 'DOWN'."""
    started = _register(pair.node)
    await pair.meet()
    result = await pair.eval(
        "R1 = erlang:spawn_request('%s', test_mod, start, [self(), 42], [monitor]), "
        "P1 = receive {spawn_reply, R1, ok, Q1} -> Q1 after 5000 -> timeout end, "
        "receive {started, 42, P1} -> is_pid(P1) after 5000 -> timeout end."
        % pair.node.node_name_
    )
    assert result == "true", pair.erl.log()
    assert len(started) == 1
    assert await pair.erl_pid_of("P1") == started[0].pid_
    result = await pair.eval(
        "P1 ! {exit, {done, 1}}, "
        "receive {'DOWN', R1, process, P1, Why1} -> Why1 after 5000 -> timeout end."
    )
    assert result == "{done,1}", pair.erl.log()


@pytest.mark.asyncio
async def test_spawn_link(pair: Pair) -> None:
    """``spawn_link/4``: the new Python process is linked to its parent."""
    started = _register(pair.node)
    await pair.meet()
    result = await pair.eval(
        "P2 = spawn_link('%s', test_mod, start, [self(), 7]), "
        "receive {started, 7, P2} -> ok after 5000 -> timeout end."
        % pair.node.node_name_
    )
    assert result == "ok", pair.erl.log()
    assert started[0].links() == {pair.erl_pid}
    assert await pair.erl_linked("P2")
    assert await pair.eval("P2 ! {exit, boom}, ok.") == "ok"
    assert (await pair.next_exit()).endswith(",boom}")


@pytest.mark.asyncio
async def test_spawn_unknown_function(pair: Pair) -> None:
    """As on an Erlang node: a pid, and its process dies with ``undef``."""
    await pair.meet()
    result = await pair.eval(
        "{P3, M3} = spawn_monitor('%s', nomod, nofun, [a, <<1>>]), "
        "receive {'DOWN', M3, process, P3, Why3} -> Why3 after 5000 -> timeout end."
        % pair.node.node_name_
    )
    assert result == "{undef,[{nomod,nofun,[a,<<1>>],[]}]}", pair.erl.log()


@pytest.mark.asyncio
async def test_spawn_factory_raises(pair: Pair) -> None:
    """The exception is the exit reason, encoded as ``rex`` returns one."""
    _register(pair.node)
    await pair.meet()
    result = await pair.eval(
        "{P4, M4} = spawn_monitor('%s', test_mod, broken, []), "
        "receive {'DOWN', M4, process, P4, Why4} -> element(1, Why4) "
        "after 5000 -> timeout end." % pair.node.node_name_
    )
    assert result == '<<"ValueError">>', pair.erl.log()


@pytest.mark.asyncio
async def test_rpc_and_erpc_calls(erl_node: ErlNode, py_node: Node) -> None:
    """``rpc:call`` and ``erpc:call`` run a Python function; the result may
    be large (it travels as the exit reason of the spawned process)."""
    node = py_node.node_name_
    expr = (
        "{rpc:call('%s', math, gcd, [12, 18]), "
        "erpc:call('%s', 'os.path', basename, [<<\"/a/b.txt\">>]), "
        "byte_size(rpc:call('%s', builtins, bytes, [100000])), "
        "rpc:call('%s', math, gcd, [12, 18], 5000)}." % (node, node, node, node)
    )
    result = await asyncio.to_thread(erl_node.eval, expr)
    assert result == '{6,<<"b.txt">>,100000,6}', erl_node.log()


@pytest.mark.asyncio
async def test_erpc_call_of_failing_function(erl_node: ErlNode, py_node: Node) -> None:
    """A Python exception is the call's result, as with ``rex``."""
    expr = "element(1, erpc:call('%s', math, no_such_function, []))."
    result = await asyncio.to_thread(erl_node.eval, expr % py_node.node_name_)
    assert result == '<<"AttributeError">>', erl_node.log()


@pytest.mark.asyncio
async def test_casts(erl_node: ErlNode, py_node: Node) -> None:
    """``erpc:cast`` and ``rpc:cast`` run the function, nothing comes back."""
    NOTES.clear()
    node = py_node.node_name_
    expr = (
        "{erpc:cast('%s', test_spawn, note, [1]), "
        "rpc:cast('%s', test_spawn, note, [{two, 2}])}." % (node, node)
    )
    assert await asyncio.to_thread(erl_node.eval, expr) == "{ok,true}", erl_node.log()
    await eventually(lambda: len(NOTES) == 2, "casts did not run: %s" % NOTES)
    assert sorted(NOTES, key=str) == [(Atom("two"), 2), 1]


#
# Hand-driven peer
#


# A connected peer with a process `remote` on it and a request id.
class Peer:
    def __init__(self, raw: RawPeer, name: str) -> None:
        self.raw = raw
        self.remote = Pid(Atom(name), 7, 0, 1)
        self.req = Reference(Atom(name), 1, b"\x00\x00\x00\x01\x00\x00\x00\x02")

    def request(
        self,
        mfa: tuple[str, str, int],
        options: Any,
        args: Any,
        number: int = 29,
        tail: tuple[Any, ...] = (),
    ) -> None:
        """``{29, ReqId, From, GroupLeader, MFA, OptList}`` and ``ArgList``."""
        m, f, a = mfa
        control = (number, self.req, self.remote, self.remote, (Atom(m), Atom(f), a))
        self.raw.send_control(control + (options,) + tail, args)


async def _peer(node: Node, epmd_port: int) -> Peer:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    raw = await RawPeer.connect(found[1])
    name = FakeNode().name
    node_flags, _, _ = await raw.handshake_as_initiator(name)
    assert node_flags & flags.DFLAG_SPAWN
    return Peer(raw, name)


@pytest.mark.asyncio
async def test_reply_flags(py_node: Node, epmd_port: int) -> None:
    """The reply says which of link and monitor were set up; the token form
    is handled like the plain one."""
    started = _register(py_node)
    peer = await _peer(py_node, epmd_port)
    monitor_opts = (Atom("monitor"), [(Atom("tag"), Atom("x"))])
    cases = [
        ([], 0),
        ([Atom("link")], 1),
        ([Atom("monitor")], 2),
        ([monitor_opts, Atom("link"), (Atom("priority"), Atom("high"))], 3),
    ]
    try:
        for number, (options, reply_flags) in enumerate(cases):
            peer.request(("test_mod", "start", 2), options, [peer.remote, number])
            reply, _ = await peer.raw.recv_control()
            pid = started[number].pid_
            assert reply == (31, peer.req, peer.remote, reply_flags, pid)
            (_, *_rest), message = await peer.raw.recv_control()
            assert message == (Atom("started"), number, pid)
            linked = {peer.remote} if reply_flags & 1 else set()
            assert started[number].links() == linked
        token = (1, 17, 0, peer.remote, 0)
        peer.request(("test_mod", "start", 2), [], [peer.remote, 9], 30, (token,))
        reply, _ = await peer.raw.recv_control()
        assert reply == (31, peer.req, peer.remote, 0, started[4].pid_)
    finally:
        peer.raw.close()


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "options",
    [
        [Atom("nonsense")],
        [Atom("monitor"), (Atom("reply"), Atom("yes"))],
        [(Atom("monitor"),)],
        [Atom("priority")],
        [7000],
        "ab",
    ],
    ids=["unknown", "reply", "1-tuple", "bare_priority", "integer", "string"],
)
async def test_bad_options(py_node: Node, epmd_port: int, options: Any) -> None:
    """Options a node may not send: the error ``badopt``, nothing started."""
    started = _register(py_node)
    peer = await _peer(py_node, epmd_port)
    try:
        peer.request(("test_mod", "start", 2), options, [peer.remote, 1])
        reply, _ = await peer.raw.recv_control()
        assert reply == (31, peer.req, peer.remote, 0, Atom("badopt"))
        assert started == []
    finally:
        peer.raw.close()


@pytest.mark.asyncio
async def test_process_that_is_over_at_once(py_node: Node, epmd_port: int) -> None:
    """An unknown function and an argument list that is not a proper list:
    a pid, then the exit signals for the monitor and the link."""
    _register(py_node)
    peer = await _peer(py_node, epmd_port)
    both = [Atom("monitor"), Atom("link")]
    undef = (Atom("undef"), [(Atom("nomod"), Atom("nofun"), [Atom("a")], [])])
    try:
        for mfa, args, reason in (
            (("nomod", "nofun", 1), [Atom("a")], undef),
            (("test_mod", "start", 2), ImproperList([1], 2), Atom("badarg")),
            (("test_mod", "start", 2), b"no list", Atom("badarg")),
            (("test_mod", "start", 2), Atom("no_list"), Atom("badarg")),
        ):
            peer.request(mfa, both, args)
            reply, _ = await peer.raw.recv_control()
            pid = reply[4]
            assert reply == (31, peer.req, peer.remote, 3, pid) and isinstance(pid, Pid)
            assert py_node.where_is_process(pid) is None
            # PEER_FLAGS has no DFLAG_EXIT_PAYLOAD: reasons come in the tuples.
            down, _ = await peer.raw.recv_control()
            assert down == (21, pid, peer.remote, peer.req, reason)
            exit_signal, _ = await peer.raw.recv_control()
            assert exit_signal == (3, pid, peer.remote, reason)
    finally:
        peer.raw.close()


@pytest.mark.asyncio
async def test_erpc_execute_call(py_node: Node, epmd_port: int) -> None:
    """What ``erpc:call`` sends: the result is the exit reason."""
    peer = await _peer(py_node, epmd_port)
    result_ref = Reference(peer.remote.node_name_, 1, b"\x00\x00\x00\x09")
    args = [result_ref, Atom("math"), Atom("gcd"), [12, 18]]
    try:
        peer.request(("erpc", "execute_call", 4), [Atom("monitor")], args)
        reply, _ = await peer.raw.recv_control()
        pid = reply[4]
        assert reply == (31, peer.req, peer.remote, 2, pid)
        down, _ = await peer.raw.recv_control()
        reason = (result_ref, Atom("return"), 6)
        assert down == (21, pid, peer.remote, peer.req, reason)
    finally:
        peer.raw.close()


@pytest.mark.asyncio
async def test_bad_dist_ext_spawn_request_arg_list(
    py_node: Node, epmd_port: int
) -> None:
    # From distribution_SUITE:bad_dist_ext_spawn_request_arg_list: a good
    # request works; one whose argument list cannot be decoded takes the
    # connection down and starts nothing, and the node goes on.
    started = _register(py_node)
    offender = await _peer(py_node, epmd_port)
    bystander = await _peer(py_node, epmd_port)
    box = Mailbox()
    py_node.register_name(box, Atom("box"))
    try:
        offender.request(("test_mod", "start", 2), [], [offender.remote, 1])
        reply, _ = await offender.raw.recv_control()
        assert reply[:4] == (31, offender.req, offender.remote, 0)

        control = (29, offender.req, offender.remote, offender.remote)
        control += ((Atom("test_mod"), Atom("start"), 2), [])
        packet = b"p" + codec.term_to_binary(control) + b"\x83\x52\x07"  # bad cache ref
        offender.raw.send(packet, 4)
        assert await offender.raw.closed_by_node()
        assert len(started) == 1

        bystander.request(("test_mod", "start", 2), [], [bystander.remote, 2])
        reply, _ = await bystander.raw.recv_control()
        assert reply == (31, bystander.req, bystander.remote, 0, started[1].pid_)
        bystander.raw.send_message(str(bystander.remote.node_name_), "box", 3)
        assert await asyncio.wait_for(box.messages_.get(), TIMEOUT) == 3
    finally:
        offender.raw.close()
        bystander.raw.close()
