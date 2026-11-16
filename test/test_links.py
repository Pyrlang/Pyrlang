"""The link protocol: LINK, UNLINK_ID, UNLINK_ID_ACK and link exit signals
(plan step PYRL-07).

With real Erlang processes of every matrix release: the Erlang side is
checked with ``process_info(Pid, links)`` and trapped exits, the Python side
through ``Process.links()``, ``Node.where_is_process`` and monitors. A
hand-driven peer (``raw_peer``) shows the signals themselves and sends what
OTP will not.
"""

import asyncio

import pytest
from conftest import TIMEOUT, Mailbox, Pair, eventually
from raw_peer import FakeNode, RawPeer
from term import Atom, Pid

from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# Control message numbers (erl_dist_protocol)
LINK, EXIT, UNLINK, UNLINK_ID, UNLINK_ID_ACK = 1, 3, 4, 35, 36


#
# With real Erlang processes
#


@pytest.mark.asyncio
async def test_link_from_erlang_then_python_exits(pair: Pair) -> None:
    await pair.meet()
    await pair.eval("link(Py).")
    assert await pair.erl_linked()
    await pair.py_linked_becomes(True)
    pair.proc.exit(Atom("boom"))
    assert (await pair.next_exit()).endswith(",boom}")
    assert not await pair.erl_linked()


@pytest.mark.asyncio
async def test_link_from_python_then_erlang_exits(pair: Pair) -> None:
    await pair.meet()
    # A second Erlang process to die; the evaluating one stays.
    await pair.eval("Victim = spawn(fun() -> receive R -> exit(R) end end).")
    victim = await pair.erl_pid_of("Victim")
    await pair.node.link(pair.proc.pid_, victim)
    is_linked = "lists:member(Py, element(2, process_info(Victim, links)))."
    await pair.eval_becomes(is_linked, "true")
    assert victim in pair.proc.links()
    await pair.eval("Victim ! boom.")
    assert await pair.py_exit_reason() == Atom("boom")
    assert not pair.py_alive()


@pytest.mark.asyncio
async def test_normal_exit_ends_the_link_only(pair: Pair) -> None:
    """Reason ``normal`` reaches a trapping Erlang process; a Python process
    linked to an Erlang process that ends normally lives on, unlinked."""
    await pair.meet()
    await pair.eval("Quiet = spawn(fun() -> receive _ -> ok end end).")
    quiet = await pair.erl_pid_of("Quiet")
    await pair.node.link(pair.proc.pid_, quiet)
    await pair.eval("link(Py).")
    await pair.py_linked_becomes(True)
    await pair.eval("Quiet ! done.")
    await eventually(lambda: quiet not in pair.proc.links(), "still linked")
    assert pair.py_alive()
    pair.proc.exit(Atom("normal"))
    exit_text = await pair.next_exit()
    assert exit_text.endswith(",normal}"), exit_text


@pytest.mark.asyncio
async def test_unlink_from_erlang(pair: Pair) -> None:
    await pair.meet()
    await pair.eval("link(Py).")
    await pair.py_linked_becomes(True)
    await pair.eval("unlink(Py).")
    await pair.py_linked_becomes(False)
    assert not await pair.erl_linked()
    # An exit after the unlink does not propagate.
    pair.proc.exit(Atom("boom"))
    assert await pair.next_exit(500) == "none"


@pytest.mark.asyncio
async def test_unlink_from_python(pair: Pair) -> None:
    await pair.meet()
    await pair.eval("Victim = spawn(fun() -> receive R -> exit(R) end end).")
    victim = await pair.erl_pid_of("Victim")
    is_linked = "lists:member(Py, element(2, process_info(Victim, links)))."
    await pair.node.link(pair.proc.pid_, victim)
    await pair.eval_becomes(is_linked, "true")
    await pair.node.unlink(pair.proc.pid_, victim)
    assert victim not in pair.proc.links()
    await pair.eval_becomes(is_linked, "false")
    # An exit after the unlink does not propagate.
    await pair.eval("Victim ! boom.")
    await pair.eval_becomes("is_process_alive(Victim).", "false")
    await asyncio.sleep(0.3)
    assert pair.py_alive()


@pytest.mark.asyncio
async def test_relink(pair: Pair) -> None:
    await pair.meet()
    for _ in range(3):
        await pair.node.link(pair.proc.pid_, pair.erl_pid)
        await pair.erl_linked_becomes(True)
        await pair.node.unlink(pair.proc.pid_, pair.erl_pid)
        await pair.erl_linked_becomes(False)
        await pair.eval("link(Py).")
        await pair.py_linked_becomes(True)
        await pair.eval("unlink(Py).")
        await pair.py_linked_becomes(False)
    await pair.eval("link(Py).")
    await pair.py_linked_becomes(True)
    pair.proc.exit(Atom("after_relink"))
    assert (await pair.next_exit()).endswith(",after_relink}")


@pytest.mark.asyncio
async def test_both_unlink_at_once(pair: Pair) -> None:
    await pair.meet()
    for _ in range(5):
        await pair.eval("link(Py).")
        await pair.py_linked_becomes(True)
        await asyncio.gather(
            pair.eval("unlink(Py)."),
            pair.node.unlink(pair.proc.pid_, pair.erl_pid),
        )
        await pair.py_linked_becomes(False)
        await pair.erl_linked_becomes(False)
    # No unlink is left half done: a new link is a link for both.
    await pair.node.link(pair.proc.pid_, pair.erl_pid)
    await pair.erl_linked_becomes(True)
    assert pair.erl_pid in pair.proc.links()


@pytest.mark.asyncio
async def test_disconnect_gives_noconnection(pair: Pair) -> None:
    await pair.meet()
    await pair.eval("link(Py).")
    await pair.py_linked_becomes(True)
    await pair.eval("erlang:disconnect_node('%s')." % pair.node.node_name_)
    assert (await pair.next_exit()).endswith(",noconnection}")
    assert await pair.py_exit_reason() == Atom("noconnection")
    assert not pair.py_alive()


@pytest.mark.asyncio
async def test_disconnect_gives_noconnection_down(pair: Pair) -> None:
    """Monitors over a lost connection fire once with ``noconnection`` on
    the Python side; the Erlang side's monitors on Python processes end."""
    await pair.meet()
    watcher = Mailbox()
    ref = pair.node.monitor_process(origin_pid=watcher.pid_, target=pair.erl_pid)
    await pair.eval("ErlMon = monitor(process, Py).")

    def erl_monitors() -> list[Pid]:
        return [p for p in pair.proc.monitored_by().values() if p == pair.erl_pid]

    await eventually(lambda: erl_monitors() != [], "no Erlang monitor")
    await pair.eval("erlang:disconnect_node('%s')." % pair.node.node_name_)
    down = await asyncio.wait_for(watcher.messages_.get(), TIMEOUT)
    assert down == (
        Atom("DOWN"),
        ref,
        Atom("process"),
        pair.erl_pid,
        Atom("noconnection"),
    )
    assert watcher.monitors() == {}
    await eventually(lambda: erl_monitors() == [], "Erlang monitor left")
    erl_down = "receive {'DOWN', ErlMon, process, Py, R} -> R after 5000 -> none end."
    assert await pair.eval(erl_down) == "noconnection"
    # The connection comes back for new traffic; nothing fires twice.
    await pair.node.send(watcher.pid_, pair.erl_pid, Atom("again"))
    assert await pair.eval("receive again -> ok after 5000 -> none end.") == "ok"
    await asyncio.sleep(0.2)
    assert watcher.messages_.empty()


@pytest.mark.asyncio
async def test_monitor_unreachable_node_gives_noconnection(py_node: Node) -> None:
    """A monitor on a process of a node that cannot be reached fires with
    ``noconnection``, as ``erlang:monitor/2`` documents."""
    watcher = Mailbox()
    ghost = Pid(node_name="ghost@127.0.0.1", id=1, serial=0, creation=4)
    ref = py_node.monitor_process(origin_pid=watcher.pid_, target=ghost)
    down = await asyncio.wait_for(watcher.messages_.get(), TIMEOUT)
    assert down == (Atom("DOWN"), ref, Atom("process"), ghost, Atom("noconnection"))
    assert watcher.monitors() == {}


@pytest.mark.asyncio
async def test_link_to_dead(pair: Pair) -> None:
    # From distribution_SUITE:link_to_dead, in both directions
    await pair.meet()
    await pair.eval("Dead = spawn(fun() -> ok end).")
    dead = await pair.erl_pid_of("Dead")
    await pair.node.link(pair.proc.pid_, dead)
    assert await pair.py_exit_reason() == Atom("noproc")

    await pair.eval("link(Py).")  # Py is dead by now
    assert (await pair.next_exit()).endswith(",noproc}")
    assert not await pair.erl_linked()
    assert await pair.next_exit(500) == "none"


#
# Hand-driven peer: the signals themselves
#


async def _raw_pair(node: Node, epmd_port: int) -> tuple[RawPeer, Pid, Process]:
    """A connected raw peer, a pid on it, and a Python process."""
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    peer = await RawPeer.connect(found[1])
    name = FakeNode().name
    await peer.handshake_as_initiator(name)
    return peer, Pid(Atom(name), 7, 0, 1), Process(passive=True)


@pytest.mark.asyncio
async def test_unlink_id_is_acknowledged(py_node: Node, epmd_port: int) -> None:
    peer, remote, proc = await _raw_pair(py_node, epmd_port)
    try:
        peer.send_control((LINK, remote, proc.pid_))
        await eventually(lambda: remote in proc.links(), "LINK not taken")
        for unlink_id in (1, 77, (1 << 64) - 1):
            peer.send_control((UNLINK_ID, unlink_id, remote, proc.pid_))
            ack, _ = await peer.recv_control()
            assert ack == (UNLINK_ID_ACK, unlink_id, proc.pid_, remote)
            assert proc.links() == set()
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_unlink_protocol_from_python(py_node: Node, epmd_port: int) -> None:
    """UNLINK_ID is sent once; until its ack the link is inactive and a LINK
    from the other side does not revive it; a foreign ack is ignored."""
    peer, remote, proc = await _raw_pair(py_node, epmd_port)
    try:
        await py_node.link(proc.pid_, remote)
        assert (await peer.recv_control())[0] == (LINK, proc.pid_, remote)
        await py_node.link(proc.pid_, remote)  # already linked: no signal
        await py_node.unlink(proc.pid_, remote)
        control, _ = await peer.recv_control()
        assert control[0] == UNLINK_ID and control[2:] == (proc.pid_, remote)
        unlink_id = control[1]
        assert 1 <= unlink_id < 1 << 64
        assert proc.links() == set()
        await py_node.unlink(proc.pid_, remote)  # not linked: no signal

        peer.send_control((LINK, remote, proc.pid_))
        peer.send_control((UNLINK_ID_ACK, unlink_id + 1, remote, proc.pid_))
        # Both ignored: an exit signal for the link has no effect now.
        peer.send_control((EXIT, remote, proc.pid_, Atom("ignored")))
        peer.send_control((LINK, remote, proc.pid_))
        await eventually(lambda: remote in proc.links(), "LINK after the exit")
        assert py_node.where_is_process(proc.pid_) is proc

        await py_node.unlink(proc.pid_, remote)
        control, _ = await peer.recv_control()
        assert control[0] == UNLINK_ID and control[1] != unlink_id
        peer.send_control((UNLINK_ID_ACK, control[1], remote, proc.pid_))
        await py_node.link(proc.pid_, remote)
        assert (await peer.recv_control())[0] == (LINK, proc.pid_, remote)
        assert remote in proc.links()
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_obsolete_unlink_is_ignored(py_node: Node, epmd_port: int) -> None:
    """UNLINK (4) is not part of the protocol since OTP 26."""
    peer, remote, proc = await _raw_pair(py_node, epmd_port)
    try:
        peer.send_control((LINK, remote, proc.pid_))
        peer.send_control((UNLINK, remote, proc.pid_))
        peer.send_control((EXIT, remote, proc.pid_, Atom("still_linked")))
        await eventually(
            lambda: py_node.where_is_process(proc.pid_) is None, "exit not taken"
        )
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_link_to_dead_process_from_peer(py_node: Node, epmd_port: int) -> None:
    peer, remote, proc = await _raw_pair(py_node, epmd_port)
    try:
        ghost = Pid(Atom(py_node.node_name_), 123456, 0, py_node.dist_.creation_)
        peer.send_control((LINK, remote, ghost))
        control, _ = await peer.recv_control()
        assert control == (EXIT, ghost, remote, Atom("noproc"))
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_exit_signal_reaches_peer(py_node: Node, epmd_port: int) -> None:
    """A linked process that exits sends EXIT; an unlinked one sends nothing."""
    peer, remote, proc = await _raw_pair(py_node, epmd_port)
    other = Process(passive=True)
    try:
        peer.send_control((LINK, remote, proc.pid_))
        peer.send_control((LINK, remote, other.pid_))
        peer.send_control((UNLINK_ID, 5, remote, other.pid_))
        assert (await peer.recv_control())[0][0] == UNLINK_ID_ACK
        other.exit(Atom("silent"))
        proc.exit(Atom("kill"))
        control, _ = await peer.recv_control()
        assert control == (EXIT, proc.pid_, remote, Atom("killed"))
    finally:
        peer.close()


@pytest.mark.asyncio
async def test_closed_connection_gives_noconnection(
    py_node: Node, epmd_port: int
) -> None:
    peer, remote, proc = await _raw_pair(py_node, epmd_port)
    unlinking = Process(passive=True)
    bystander = Process(passive=True)
    down = Mailbox()
    py_node.monitor_process(origin_pid=down.pid_, target=proc.pid_)
    peer.send_control((LINK, remote, proc.pid_))
    peer.send_control((LINK, remote, unlinking.pid_))
    await eventually(lambda: remote in unlinking.links(), "LINK not taken")
    await py_node.unlink(unlinking.pid_, remote)  # never acknowledged
    peer.close()
    message = await asyncio.wait_for(down.messages_.get(), TIMEOUT)
    assert message[3:] == (proc.pid_, Atom("noconnection"))
    assert py_node.where_is_process(unlinking.pid_) is unlinking
    assert py_node.where_is_process(bystander.pid_) is bystander
