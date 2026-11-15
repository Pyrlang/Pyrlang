"""Terms survive a trip from Erlang through Pyrlang and back.

Run against every release of the OTP matrix.
"""

import asyncio

import pytest
from conftest import TIMEOUT, ErlNode, Mailbox, Otp
from term import Atom, BitString, Record

from pyrlang.node import Node

pytestmark = pytest.mark.erlang


@pytest.mark.asyncio
async def test_bitstring_echo(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """Bitstrings arrive as ``BitString`` and go back as the same bitstrings,
    not as tuples (TERM-20)."""
    mailbox = Mailbox()
    py_node.register_name(mailbox, Atom("bits"))
    wait_ms = int(TIMEOUT * 1000)
    expr = (
        "{bits, '%s'} ! {self(), <<5:7>>, <<1,2,3:4>>}, "
        "receive R -> R after %d -> timeout end." % (py_node.node_name_, wait_ms)
    )
    erlang_side = asyncio.create_task(asyncio.to_thread(erl_node.eval, expr))
    try:
        sender, *bits = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
    except TimeoutError:
        # The eval thread ends when the fixture stops erl; drop its result.
        erlang_side.cancel()
        pytest.fail("nothing arrived; Erlang log:\n" + erl_node.log())
    assert bits == [BitString(b"\x0a", 7), BitString(b"\x01\x02\x30", 4)]
    await py_node.send(sender=mailbox.pid_, receiver=sender, message=tuple(bits))
    assert await erlang_side == "{<<5:7>>,<<1,2,3:4>>}", erl_node.log()


@pytest.mark.asyncio
async def test_native_record_echo(otp: Otp, erl_node: ErlNode, py_node: Node) -> None:
    """Native records arrive as ``Record`` and go back ``=:=`` (PYRL-16)."""
    # From native_record_SUITE:dist
    if otp.major < 29:
        pytest.skip("native records need OTP 29")
    mailbox = Mailbox()
    py_node.register_name(mailbox, Atom("records"))
    wait_ms = int(TIMEOUT * 1000)
    # Twice, as the suite does: the second time the peer may refer to the
    # record's atoms through its atom cache.
    expr = (
        "Rs = py_records:records(), "
        "[begin {records, '%s'} ! {self(), Rs}, "
        "receive R -> R =:= Rs after %d -> timeout end end || _ <- [1, 2]]."
        % (py_node.node_name_, wait_ms)
    )
    erlang_side = asyncio.create_task(asyncio.to_thread(erl_node.eval, expr))
    for _ in range(2):
        try:
            sender, records = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
        except TimeoutError:
            erlang_side.cancel()
            pytest.fail("nothing arrived; Erlang log:\n" + erl_node.log())
        py_records = Atom("py_records")
        assert records == [
            Record(py_records, "py_exported", True, {"a": 1, "b": [Atom("x"), 2]}),
            Record(py_records, "py_local", False, {"x": (1, 2), "y": []}),
            Record(py_records, "py_empty", False, {}),
            Record(
                py_records,
                "py_exported",
                True,
                {
                    "a": Record(
                        py_records,
                        "py_local",
                        False,
                        {"x": Record(py_records, "py_empty", False, {}), "y": []},
                    ),
                    "b": Atom("two"),
                },
            ),
        ]
        await py_node.send(sender=mailbox.pid_, receiver=sender, message=records)
    assert await erlang_side == "[true,true]", erl_node.log()
