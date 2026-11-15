"""A node's creation is never zero and is in every pid it makes (plan step
PYRL-06). Erlang inspects the pids it is sent; a raw peer reads the creation
from the handshake.
"""

import asyncio
import time

import pytest
from conftest import COOKIE, TIMEOUT, ErlNode, Mailbox, Otp, xfail_from_otp_26
from raw_peer import FakeNode, RawPeer
from term import Atom

from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.node import Node
from pyrlang.process import Process

pytestmark = pytest.mark.erlang

# An Erlang process `inspect` that answers a list of pids with, per pid, its
# node and its creation (the last four bytes of NEW_PID_EXT), and the number
# of distinct pids.
INSPECT = (
    "register(inspect, spawn(fun Loop() -> receive {From, Pids} -> "
    "From ! {[{node(P), binary:decode_unsigned(binary:part(term_to_binary(P), "
    "byte_size(term_to_binary(P)), -4))} || P <- Pids], "
    "length(lists:usort(Pids))}, Loop() end end))."
)


async def _inspect(node: Node, erl_node: ErlNode, pids: list[object]) -> tuple:
    """What Erlang sees in ``pids``: ([(node, creation)], distinct count)."""
    mailbox = Mailbox()
    await asyncio.wait_for(
        node.send(
            sender=mailbox.pid_,
            receiver=(Atom(erl_node.name), Atom("inspect")),
            message=(mailbox.pid_, pids),
        ),
        TIMEOUT,
    )
    reply: tuple = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
    return reply


@pytest.mark.asyncio
async def test_system_pids_have_the_node_creation(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """``rex`` and ``net_kernel`` exist before EPMD answered; their pids and
    a later one carry the same non-zero creation, the one of the handshake."""
    xfail_from_otp_26(otp, request)
    erl_node.eval(INSPECT)
    pids = [
        py_node.where_is(Atom("rex")),
        py_node.where_is(Atom("net_kernel")),
        Mailbox().pid_,
    ]
    seen, distinct = await _inspect(py_node, erl_node, pids)
    creation = py_node.dist_.creation_
    assert 4 <= creation <= 0xFFFFFFFF
    assert seen == [(Atom(py_node.node_name_), creation)] * 3
    assert distinct == 3


@pytest.mark.asyncio
async def test_many_pids_are_distinct(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    xfail_from_otp_26(otp, request)
    erl_node.eval(INSPECT)
    processes = [Process(passive=True) for _ in range(1000)]
    seen, distinct = await _inspect(py_node, erl_node, [p.pid_ for p in processes])
    assert distinct == 1000
    assert set(seen) == {(Atom(py_node.node_name_), py_node.dist_.creation_)}


@pytest.mark.asyncio
async def test_creation_selection(epmd_port: int) -> None:
    # From distribution_SUITE:creation_selection: every start of a node gives
    # a creation in 4..2^32-1, and not the one of an earlier start.
    name = FakeNode("pyc").name
    creations = []
    for _ in range(5):
        node = Node(node_name=name, cookie=COOKIE)
        try:
            # A pid made at once, before the node reached EPMD.
            early = Process(passive=True).pid_
            deadline = time.monotonic() + TIMEOUT
            while (found := await EPMDClient.query_node(name, epmd_port)) is None:
                assert time.monotonic() < deadline
                await asyncio.sleep(0.05)
            peer = await RawPeer.connect(found[1])
            _, creation, _ = await peer.handshake_as_initiator(FakeNode().name)
            peer.close()
            assert early.creation_ == creation
            creations.append(creation)
        finally:
            node.destroy()
            await asyncio.sleep(0.2)  # EPMD drops the name when the socket closes
    assert all(4 <= c <= 0xFFFFFFFF for c in creations), creations
    assert len(set(creations)) == len(creations), creations
