"""Terms survive a trip from Erlang through Pyrlang and back.

Run against every release of the OTP matrix; OTP 26 and newer refuse the
handshake until PYRL-08.
"""

import asyncio

import pytest
from conftest import TIMEOUT, ErlNode, Mailbox, Otp, xfail_from_otp_26
from term import Atom, BitString

from pyrlang.node import Node

pytestmark = pytest.mark.erlang


@pytest.mark.asyncio
async def test_bitstring_echo(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """Bitstrings arrive as ``BitString`` and go back as the same bitstrings,
    not as tuples (TERM-20)."""
    xfail_from_otp_26(otp, request)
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
