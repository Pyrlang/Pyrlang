"""Challenges, digests and cookies in the handshake (plan step PYRL-05)."""

import asyncio
import logging
import struct
from collections.abc import AsyncIterator

import pytest
import pytest_asyncio
from conftest import TIMEOUT, ErlNode, Mailbox, Otp, xfail_from_otp_26
from raw_peer import FakeNode, RawPeer, challenge_packet, name_packet
from term import Atom

from pyrlang.dist_proto import handshake
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import DistributionError
from pyrlang.node import Node

# Cookie, challenge and binary:encode_hex(erlang:md5([atom_to_list(Cookie) |
# integer_to_list(Challenge)])) as printed by OTP 29 (dist_util:gen_digest).
OTP_DIGESTS = [
    ("PYRLANG_TEST_COOKIE", 0, "FAA481799F60D441252FB7BB8A245796"),
    ("PYRLANG_TEST_COOKIE", 1, "8BC04BD8579B88DB8B8CF34F3615A833"),
    ("abc", 4294967295, "BEEC35CC2E8E170D9C45291C5C1EB475"),
    ("café ÿ", 123456789, "15FCB54345A8A18411E4485C1B1B5757"),
    ("", 42, "A1D0C6E83F027327D8461063F4AC58A6"),
]

# A cookie outside ASCII; OTP takes a cookie's characters as bytes.
LATIN1_COOKIE = "café ÿ"


@pytest.mark.parametrize("cookie, challenge, expected", OTP_DIGESTS)
def test_digest_equals_otp(cookie: str, challenge: int, expected: str) -> None:
    assert handshake.digest(challenge, cookie) == bytes.fromhex(expected)
    assert handshake.digest_matches(bytes.fromhex(expected), challenge, cookie)
    assert not handshake.digest_matches(bytes(16), challenge, cookie)


def test_cookie_outside_latin1() -> None:
    """OTP's md5 raises badarg for such a cookie; the error does not quote it."""
    with pytest.raises(DistributionError) as error:
        handshake.digest(1, "secretй")
    assert "secret" not in str(error.value)


async def _dist_port(node: Node, epmd_port: int) -> int:
    found = await EPMDClient.query_node(node.node_name_, epmd_port)
    assert found is not None
    return found[1]


@pytest_asyncio.fixture
async def fake_node(epmd_port: int) -> AsyncIterator[FakeNode]:
    """A raw-socket node registered in EPMD."""
    node = FakeNode()
    try:
        await node.start(epmd_port)
        yield node
    finally:
        node.stop()


def _send(node: Node, peer_name: str) -> asyncio.Task[None]:
    return asyncio.create_task(
        node.send(sender=None, receiver=(Atom(peer_name), Atom("x")), message=1)
    )


@pytest.mark.erlang
@pytest.mark.asyncio
async def test_wrong_digest_from_initiator(py_node: Node, epmd_port: int) -> None:
    """A peer that does not know the cookie is cut off and learns nothing:
    no ack, so no digest of its own challenge."""
    peer = await RawPeer.connect(await _dist_port(py_node, epmd_port))
    try:
        await peer.handshake_as_initiator(FakeNode().name, cookie="NOT_THE_COOKIE")
    except (AssertionError, asyncio.IncompleteReadError):
        assert await peer.closed_by_node()
    else:
        pytest.fail("the handshake went through with a wrong cookie")
    finally:
        peer.close()


@pytest.mark.erlang
@pytest.mark.asyncio
async def test_wrong_digest_from_acceptor(py_node: Node, fake_node: FakeNode) -> None:
    """An acceptor that acks with a wrong digest: closed, and the send raises."""
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"sok")
    peer.send(challenge_packet(fake_node.name, 7))
    reply = await peer.recv()
    assert reply[:1] == b"r"
    peer.send(b"a" + bytes(16))
    with pytest.raises(DistributionError, match="digest"):
        await asyncio.wait_for(sending, TIMEOUT)
    assert await peer.closed_by_node()


@pytest.mark.erlang
@pytest.mark.asyncio
async def test_challenges_differ_and_stay_out_of_the_log(
    py_node: Node, epmd_port: int, fake_node: FakeNode, caplog: pytest.LogCaptureFixture
) -> None:
    """Each handshake gets a new 32-bit challenge, in both roles, and neither
    challenges, digests nor the cookie reach the log at any level."""
    caplog.set_level(logging.DEBUG)
    secrets: list[str] = [py_node.get_cookie()]
    challenges = []
    port = await _dist_port(py_node, epmd_port)
    for _ in range(4):
        peer = await RawPeer.connect(port)
        peer.send(name_packet(FakeNode().name))
        assert await peer.recv() == b"sok"
        _, challenge, _, _ = await peer.recv_challenge()
        challenges.append(challenge)
        peer.close()
    sending = _send(py_node, fake_node.name)
    peer = await fake_node.accept()
    await peer.recv_name()
    peer.send(b"sok")
    peer.send(challenge_packet(fake_node.name, 3735928559))
    reply = await peer.recv()
    (challenge,) = struct.unpack(">I", reply[1:5])
    challenges.append(challenge)
    peer.send(b"a" + handshake.digest(challenge, py_node.get_cookie()))
    await asyncio.wait_for(sending, TIMEOUT)

    assert len(set(challenges)) == len(challenges)
    assert all(0 <= c < 1 << 32 for c in challenges)
    secrets += [str(c) for c in challenges] + ["3735928559"]
    secrets += [repr(reply[5:])[2:-1], reply[5:].hex()]
    for record in caplog.records:
        text = record.getMessage()
        for secret in secrets:
            assert secret not in text, text


@pytest.mark.erlang
@pytest.mark.asyncio
@pytest.mark.parametrize("py_node", [LATIN1_COOKIE], indirect=True)
async def test_latin1_cookie(
    otp: Otp, erl_node: ErlNode, py_node: Node, request: pytest.FixtureRequest
) -> None:
    """A cookie with characters above 127 works in both directions."""
    xfail_from_otp_26(otp, request)
    erl_node.eval("erlang:set_cookie(node(), 'caf\\x{e9} \\x{ff}').")
    erl_node.eval(
        "register(echo, spawn(fun Loop() -> "
        "receive {From, M} -> From ! {echo, M}, Loop() end end))."
    )
    mailbox = Mailbox()
    await asyncio.wait_for(
        py_node.send(
            sender=mailbox.pid_,
            receiver=(Atom(erl_node.name), Atom("echo")),
            message=(mailbox.pid_, Atom("hi")),
        ),
        TIMEOUT,
    )
    reply = await asyncio.wait_for(mailbox.messages_.get(), TIMEOUT)
    assert reply == (Atom("echo"), Atom("hi")), erl_node.log()
    # And accepting: drop the connection, then let Erlang connect.
    erl_node.eval("erlang:disconnect_node('%s')." % py_node.node_name_)
    await asyncio.sleep(0.5)
    ping = "net_adm:ping('%s')." % py_node.node_name_
    assert await asyncio.to_thread(erl_node.eval, ping) == "pong", erl_node.log()
