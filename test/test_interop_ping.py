"""A Pyrlang node and a real Erlang node reach each other (plan step PYRL-01).

Baseline, run against every release of the OTP matrix. OTP 26 and newer
refuse Pyrlang during the handshake: since OTP 26 ``DFLAG_V4_NC`` and
``DFLAG_UNLINK_ID`` are mandatory and Pyrlang does not send them yet.
"""

import asyncio

import pytest
from conftest import TIMEOUT, ErlNode, Mailbox, Otp, xfail_from_otp_26
from term import Atom

from pyrlang.node import Node

pytestmark = pytest.mark.erlang


@pytest.mark.asyncio
async def test_ping_from_erlang(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """``net_adm:ping/1`` from Erlang answers ``pong``.

    OTP 26-29 answer ``pang`` and log (OTP 29.1.2; 26.2.5.21 alike)::

        ** 'erl1413129_0@127.0.0.1': Connection attempt to node
        'py1413129_1@127.0.0.1' aborted since it cannot handle
        ["V4_NC", "UNLINK_ID"].**
    """
    xfail_from_otp_26(otp, request)
    # The Erlang side runs the ping in a blocking eval; keep the loop free.
    result = await asyncio.to_thread(
        erl_node.eval, "net_adm:ping('%s')." % py_node.node_name_
    )
    assert result == "pong", erl_node.log()


@pytest.mark.asyncio
async def test_ping_from_python(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """A message sent from Pyrlang to a registered Erlang process is
    answered back to the sending Pyrlang process.

    OTP 26-29 refuse the connection and log (OTP 29.1.2)::

        ** 'erl1413602_0@127.0.0.1': Connection attempt from node
        'py1413602_1@127.0.0.1' rejected since it cannot handle
        ["V4_NC", "UNLINK_ID"].**
    """
    xfail_from_otp_26(otp, request)
    erl_node.eval(
        "register(echo, spawn(fun Loop() -> "
        "receive {From, M} -> From ! {echo, M}, Loop() end end))."
    )
    mailbox = Mailbox()
    try:
        await asyncio.wait_for(
            py_node.send(
                sender=mailbox.pid_,
                receiver=(Atom(erl_node.name), Atom("echo")),
                message=(mailbox.pid_, Atom("hello")),
            ),
            TIMEOUT,
        )
        reply = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
    except TimeoutError:
        pytest.fail("no reply; Erlang log:\n" + erl_node.log())
    assert reply == (Atom("echo"), Atom("hello")), erl_node.log()
