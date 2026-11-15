"""Exit signals whose reason travels as payload (plan step PYRL-12):
``PAYLOAD_EXIT``, ``PAYLOAD_EXIT2``, ``PAYLOAD_MONITOR_P_EXIT`` and the
``_TT`` forms of the first two.

With real Erlang of every matrix release: a link exit, ``exit/2`` and a
monitor's ``DOWN``, each in both directions, with a reason of 100 kB. A
hand-driven peer shows what Pyrlang sends with and without the peer's
``DFLAG_EXIT_PAYLOAD`` and sends the token forms.
"""

import asyncio
import logging
from typing import Any

import pytest
from conftest import TIMEOUT, Mailbox, Pair, eventually
from raw_peer import PEER_FLAGS, FakeNode, RawPeer
from term import Atom, Pid, Reference

from pyrlang.dist_proto import flags
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# The same 100 kB reason on both sides.
BIG_ERL = '{big, binary:copy(<<"x">>, 100000), [1, 2, 3]}'
BIG_PY = (Atom("big"), b"x" * 100000, "\x01\x02\x03")


def _numbers(caplog: pytest.LogCaptureFixture) -> set[int]:
    """Numbers of the control messages the node logged at DEBUG."""
    numbers = set()
    for record in caplog.records:
        if record.msg == "Dist msg_t=%s; ctrl_t=%s" and record.args:
            numbers.add(record.args[1][0])  # type: ignore[index]  # (msg, control)
    return numbers


@pytest.fixture
def debug_log(caplog: pytest.LogCaptureFixture) -> pytest.LogCaptureFixture:
    caplog.set_level(logging.DEBUG, logger="pyrlang.dist_proto.base_dist_protocol")
    return caplog


#
# Erlang -> Python
#


@pytest.mark.asyncio
async def test_link_exit_from_erlang(
    pair: Pair, debug_log: pytest.LogCaptureFixture
) -> None:
    await pair.meet()
    await pair.eval("spawn(fun() -> link(Py), exit(%s) end), ok." % BIG_ERL)
    assert await pair.py_exit_reason() == BIG_PY
    assert 24 in _numbers(debug_log)  # PAYLOAD_EXIT


@pytest.mark.asyncio
async def test_exit2_from_erlang(
    pair: Pair, debug_log: pytest.LogCaptureFixture
) -> None:
    await pair.meet()
    await pair.eval("exit(Py, %s), ok." % BIG_ERL)
    assert await pair.py_exit_reason() == BIG_PY
    assert 26 in _numbers(debug_log)  # PAYLOAD_EXIT2


@pytest.mark.asyncio
async def test_down_from_erlang(
    pair: Pair, debug_log: pytest.LogCaptureFixture
) -> None:
    await pair.meet()
    await pair.eval("Dying = spawn(fun() -> receive go -> exit(%s) end end)." % BIG_ERL)
    dying = await pair.erl_pid_of("Dying")
    watcher = Mailbox()
    ref = pair.node.monitor_process(origin_pid=watcher.pid_, target=dying)
    await pair.eval_becomes(
        "element(2, process_info(Dying, monitored_by)) =/= [].", "true"
    )
    await pair.eval("Dying ! go, ok.")
    down = await asyncio.wait_for(watcher.messages_.get(), TIMEOUT)
    assert down == (Atom("DOWN"), ref, Atom("process"), dying, BIG_PY)
    assert 28 in _numbers(debug_log)  # PAYLOAD_MONITOR_P_EXIT


#
# Python -> Erlang
#


@pytest.mark.asyncio
async def test_link_exit_from_python(pair: Pair) -> None:
    await pair.meet()
    await pair.eval("link(Py), ok.")
    await pair.py_linked_becomes(True)
    pair.proc.exit(BIG_PY)
    same = await pair.eval(
        "receive {'EXIT', Py, Why} -> Why =:= %s after 5000 -> timeout end." % BIG_ERL
    )
    assert same == "true", pair.erl.log()


@pytest.mark.asyncio
async def test_exit2_from_python(pair: Pair) -> None:
    await pair.meet()
    await pair.eval(
        "{Helper, HRef} = spawn_monitor(fun() -> receive stop -> ok end end)."
    )
    helper = await pair.erl_pid_of("Helper")
    pair.node.exit_process(sender=pair.proc.pid_, receiver=helper, reason=BIG_PY)
    same = await pair.eval(
        "receive {'DOWN', HRef, process, Helper, Why} -> Why =:= %s "
        "after 5000 -> timeout end." % BIG_ERL
    )
    assert same == "true", pair.erl.log()


@pytest.mark.asyncio
async def test_down_from_python(pair: Pair) -> None:
    await pair.meet()
    await pair.eval("Ref = monitor(process, Py), ok.")
    # Signals keep their order: once this later message is here, the
    # MONITOR_P before it has been taken.
    await pair.erl_pid_of("self()")
    pair.proc.exit(BIG_PY)
    same = await pair.eval(
        "receive {'DOWN', Ref, process, Py, Why} -> Why =:= %s "
        "after 5000 -> timeout end." % BIG_ERL
    )
    assert same == "true", pair.erl.log()


@pytest.mark.asyncio
async def test_undefined_as_message(pair: Pair) -> None:
    """``None`` is the atom ``undefined``: a message like any other, not
    "no message" (it used to be sent as a SEND without payload)."""
    await pair.meet()
    await pair.node.send(sender=None, receiver=pair.erl_pid, message=None)
    assert await pair.eval("receive M -> M after 5000 -> timeout end.") == "undefined"


#
# Hand-driven peer
#


async def _raw(node: Node, epmd_port: int, peer_flags: int) -> tuple[RawPeer, Pid]:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    name = FakeNode().name
    await peer.handshake_as_initiator(name, peer_flags=peer_flags)
    return peer, Pid(Atom(name), 7, 0, 1)


@pytest.mark.asyncio
@pytest.mark.parametrize("has_flag", [True, False], ids=["EXIT_PAYLOAD", "no_flag"])
async def test_what_pyrlang_sends(
    py_node: Node, epmd_port: int, has_flag: bool
) -> None:
    """With the peer's flag the reason is the payload (24, 26, 28); without
    it the reason stays in the control tuple (3, 8, 21)."""
    peer_flags = PEER_FLAGS | (flags.DFLAG_EXIT_PAYLOAD if has_flag else 0)
    peer, remote = await _raw(py_node, epmd_port, peer_flags)
    linked, monitored, killer = (Process(passive=True) for _ in range(3))
    ref = Reference(remote.node_name_, 1, b"\x00\x00\x00\x07")
    reason: Any = (Atom("why"), None)
    try:
        peer.send_control((1, remote, linked.pid_))
        peer.send_control((19, remote, monitored.pid_, ref))
        await eventually(lambda: remote in linked.links(), "LINK not taken")
        linked.exit(reason)
        expected: tuple[Any, Any] = (
            ((24, linked.pid_, remote), reason)
            if has_flag
            else ((3, linked.pid_, remote, reason), None)
        )
        assert await peer.recv_control() == expected

        monitored.exit(reason)
        expected = (
            ((28, monitored.pid_, remote, ref), reason)
            if has_flag
            else ((21, monitored.pid_, remote, ref, reason), None)
        )
        assert await peer.recv_control() == expected

        py_node.exit_process(sender=killer.pid_, receiver=remote, reason=reason)
        expected = (
            ((26, killer.pid_, remote), reason)
            if has_flag
            else ((8, killer.pid_, remote, reason), None)
        )
        assert await peer.recv_control() == expected
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_payload_forms_from_peer(py_node: Node, epmd_port: int) -> None:
    """24-28 from a peer act as EXIT, EXIT2 and MONITOR_P_EXIT; the token of
    25 and 27 is dropped."""
    peer, remote = await _raw(py_node, epmd_port, PEER_FLAGS)
    token = (1, 17, 0, remote, 0)
    down = Mailbox()
    procs = [Process(passive=True) for _ in range(5)]
    for proc in procs:
        py_node.monitor_process(origin_pid=down.pid_, target=proc.pid_)
    unlinked, linked, linked_tt, killed, killed_tt = procs
    try:
        # 28 is answered only for a monitor that exists, as in OTP.
        ref = py_node.monitor_process(origin_pid=down.pid_, target=remote)
        assert await peer.recv_control() == ((19, down.pid_, remote, ref), None)
        peer.send_control((1, remote, linked.pid_))
        peer.send_control((1, remote, linked_tt.pid_))
        peer.send_control((24, remote, unlinked.pid_), Atom("ignored"))
        peer.send_control((24, remote, linked.pid_), (Atom("r"), 24))
        peer.send_control((25, remote, linked_tt.pid_, token), (Atom("r"), 25))
        peer.send_control((26, remote, killed.pid_), (Atom("r"), 26))
        peer.send_control((27, remote, killed_tt.pid_, token), (Atom("r"), 27))
        peer.send_control((28, remote, down.pid_, ref), (Atom("r"), 28))
        got = [await asyncio.wait_for(down.messages_.get(), TIMEOUT) for _ in range(5)]
        reasons = {m[3]: m[4] for m in got if m[2] == Atom("process")}
        assert reasons == {
            linked.pid_: (Atom("r"), 24),
            linked_tt.pid_: (Atom("r"), 25),
            killed.pid_: (Atom("r"), 26),
            killed_tt.pid_: (Atom("r"), 27),
            remote: (Atom("r"), 28),
        }
        assert py_node.where_is_process(unlinked.pid_) is unlinked
    finally:
        peer.close()
