"""The EPMD client and nodes without EPMD (plan step PYRL-18).

The tests with real Erlang nodes run against OTP's ``epmd`` of each release
and against the Python EPMD server (package ``epmd``). A stand-in EPMD on a
plain socket gives the replies a real EPMD cannot be made to give: an error
result, a reply in several TCP segments, a malformed one.
"""

import asyncio
import contextlib
import re
import struct
import subprocess
import time
from collections.abc import AsyncIterator, Iterator
from typing import Any

import pytest
import pytest_asyncio
from conftest import (
    COOKIE,
    TIMEOUT,
    ErlNode,
    Mailbox,
    Otp,
    otp_epmd,
    python_epmd,
    started_node,
    unique_name,
)
from term import Atom

from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import (
    DistributionError,
    EPMDClientError,
    EPMDConnectionError,
    NodeException,
)
from pyrlang.node import Node


@pytest.fixture(params=["otp", "python"])
def epmd_port(
    request: pytest.FixtureRequest, otp: Otp, monkeypatch: pytest.MonkeyPatch
) -> Iterator[int]:
    """Replaces conftest's fixture for this module: OTP's ``epmd`` of the
    release, then the Python EPMD server; ``ERL_EPMD_PORT`` is set."""
    manager = otp_epmd(otp) if request.param == "otp" else python_epmd()
    with manager as port:
        monkeypatch.setenv("ERL_EPMD_PORT", str(port))
        yield port


def _free_port() -> int:
    import socket

    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        port: int = s.getsockname()[1]
        return port


async def _port2(epmd_port: int, alive: str) -> bytes:
    """EPMD's raw answer to ``EPMD_PORT2_REQ`` for ``alive``."""
    reader, writer = await asyncio.open_connection("127.0.0.1", epmd_port)
    request = b"\x7a" + alive.encode("ascii")
    writer.write(struct.pack(">H", len(request)) + request)
    try:
        return await asyncio.wait_for(reader.read(), TIMEOUT)
    finally:
        writer.close()


#
# Real EPMDs and real Erlang nodes
#


@pytest.mark.erlang
@pytest.mark.asyncio
async def test_epmd_names_lists_the_node(otp: Otp, epmd_port: int) -> None:
    """``epmd -names`` shows the Python node with the port it listens on;
    ``Node(dist_port=...)`` chooses that port."""
    port = _free_port()
    async with started_node(epmd_port, dist_port=port) as node:
        alive = node.node_name_.split("@")[0]
        out = await asyncio.to_thread(
            subprocess.run,
            [otp.tool("epmd"), "-port", str(epmd_port), "-names"],
            capture_output=True,
            text=True,
            timeout=TIMEOUT,
        )
        # From epmd_SUITE:names_stdout
        assert "epmd: up and running on port %d" % epmd_port in out.stdout, out
        assert "name %s at port %d" % (alive, port) in out.stdout, out
        dump = await asyncio.to_thread(
            subprocess.run,
            [otp.tool("epmd"), "-port", str(epmd_port), "-dump"],
            capture_output=True,
            text=True,
            timeout=TIMEOUT,
        )
        active = r"^active name     <%s> at port %d, fd = \d+$" % (alive, port)
        assert re.search(active, dump.stdout, re.M), dump
        # The port really is the node's: something listens there.
        _, writer = await asyncio.open_connection("127.0.0.1", port)
        writer.close()


@pytest.mark.erlang
@pytest.mark.asyncio
async def test_erlang_finds_the_node(erl_node: ErlNode, py_node: Node) -> None:
    alive = py_node.node_name_.split("@")[0]
    expr = '{erl_epmd:port_please("%s", "127.0.0.1"), net_adm:ping(\'%s\')}.' % (
        alive,
        py_node.node_name_,
    )
    result = await asyncio.to_thread(erl_node.eval, expr)
    assert result == "{{port,%d,6},pong}" % py_node.dist_.in_port_, erl_node.log()
    # Both nodes are in the EPMD's list. (names/0 would ask the address of
    # the host name; the test's EPMDs listen on 127.0.0.1.)
    listed = await asyncio.to_thread(
        erl_node.eval, "{ok, Ns} = net_adm:names('127.0.0.1'), lists:sort(Ns)."
    )
    assert re.fullmatch(
        r'\[\{"%s",\d+\},\{"%s",%d\}\]'
        % (erl_node.name.split("@")[0], alive, py_node.dist_.in_port_),
        listed,
    ), listed


@pytest.mark.erlang
@pytest.mark.asyncio
@pytest.mark.parametrize("hidden", [False, True], ids=["visible", "hidden"])
async def test_hidden_and_visible_nodes(
    erl_node: ErlNode, epmd_port: int, hidden: bool
) -> None:
    """A node that is not hidden appears in ``nodes()``, a hidden one only
    in ``nodes(hidden)``; EPMD has them as types 77 and 72."""
    async with started_node(epmd_port, hidden=hidden) as node:
        name = node.node_name_
        expr = (
            "pong = net_adm:ping('%s'), "
            "{lists:member('%s', nodes()), lists:member('%s', nodes(hidden))}."
            % (name, name, name)
        )
        result = await asyncio.to_thread(erl_node.eval, expr)
        expected = "{false,true}" if hidden else "{true,false}"
        assert result == expected, erl_node.log()
        answer = await _port2(epmd_port, name.split("@")[0])
        assert answer[:2] == b"\x77\x00" and answer[4] == (72 if hidden else 77)


@pytest.mark.erlang
@pytest.mark.asyncio
async def test_connect_without_epmd(otp: Otp, monkeypatch: pytest.MonkeyPatch) -> None:
    # After distribution_SUITE:no_epmd and epmd_module: no EPMD runs at all
    """An Erlang node started with ``-start_epmd false -erl_epmd_port N``
    and a Pyrlang node with ``epmd=False`` talk after ``Node.connect``."""
    monkeypatch.setenv("ERL_EPMD_PORT", str(_free_port()))  # nothing listens
    erl_port = _free_port()
    erl = ErlNode(otp, _free_port(), args=("-erl_epmd_port", str(erl_port)))
    node = Node(node_name=unique_name("py"), cookie=COOKIE, epmd=False)
    try:
        await node.wait_started()
        assert await asyncio.to_thread(erl.eval, "node().") == "'%s'" % erl.name
        box = Mailbox()
        node.register_name(box, Atom("box"))
        await node.connect(erl.name, "127.0.0.1", erl_port)
        await node.connect(erl.name, "127.0.0.1", erl_port)  # already connected
        name = node.node_name_
        expr = (
            "{box, '%s'} ! {self(), hello}, "
            "{net_adm:ping('%s'), lists:member('%s', nodes()), "
            "receive R -> R after 10000 -> timeout end}." % (name, name, name)
        )
        erlang_side = asyncio.create_task(asyncio.to_thread(erl.eval, expr))
        sender, hello = await asyncio.wait_for(box.messages_.get(), TIMEOUT)
        assert hello == Atom("hello")
        await node.send(sender=box.pid_, receiver=sender, message=Atom("world"))
        assert await erlang_side == "{pong,true,world}", erl.log()
        # Another node cannot be found without EPMD, and a wrong port fails.
        with pytest.raises(NodeException, match="Node.connect"):
            await node.send(None, (Atom("other@127.0.0.1"), Atom("x")), 1)
        with pytest.raises(DistributionError):
            await node.connect("other@127.0.0.1", "127.0.0.1", _free_port())
    finally:
        node.destroy()
        erl.stop()


#
# A stand-in EPMD
#


# EPMD_ALIVE2_X_RESP: registered, creation 7.
REGISTERED = [b"\x76\x00\x00\x00\x00\x07"]


# Answers with scripted bytes, one piece per TCP segment, and keeps what it
# was asked.
class FakeEpmd:
    def __init__(
        self,
        alive: list[bytes] | None = None,
        port: list[bytes] | None = None,
        hang: bool = False,
    ) -> None:
        """:param alive: the reply to a registration (default: registered);
            the connection stays open after it, as with EPMD, unless the
            reply is empty
        :param port: the reply to any other request; the connection is
            closed after it, as with EPMD
        :param hang: answer nothing and keep every connection open
        """
        self.alive_ = REGISTERED if alive is None else alive
        self.port_ = port or []
        self.hang_ = hang
        self.requests: list[bytes] = []
        self.port = 0
        self.server_: asyncio.Server | None = None
        self.writers_: list[asyncio.StreamWriter] = []

    async def _serve(self, r: asyncio.StreamReader, w: asyncio.StreamWriter) -> None:
        self.writers_.append(w)
        try:
            (size,) = struct.unpack(">H", await r.readexactly(2))
            request = await r.readexactly(size)
            self.requests.append(request)
            if self.hang_:
                return
            registration = request[:1] == b"\x78"  # EPMD_ALIVE2_REQ
            pieces = self.alive_ if registration else self.port_
            for piece in pieces:
                w.write(piece)
                await w.drain()
                await asyncio.sleep(0.05)
            if not registration or not pieces:
                w.close()
        except (asyncio.IncompleteReadError, ConnectionError):
            pass

    async def start(self) -> None:
        self.server_ = await asyncio.start_server(self._serve, "127.0.0.1", 0)
        self.port = self.server_.sockets[0].getsockname()[1]

    def stop(self) -> None:
        if self.server_ is not None:
            self.server_.close()
        for w in self.writers_:
            w.close()


@contextlib.asynccontextmanager
async def fake_epmd(
    monkeypatch: pytest.MonkeyPatch,
    alive: list[bytes] | None = None,
    port: list[bytes] | None = None,
    hang: bool = False,
) -> AsyncIterator[FakeEpmd]:
    """A started stand-in EPMD that ``ERL_EPMD_PORT`` points at."""
    epmd = FakeEpmd(alive, port, hang)
    await epmd.start()
    monkeypatch.setenv("ERL_EPMD_PORT", str(epmd.port))
    try:
        yield epmd
    finally:
        epmd.stop()


@pytest_asyncio.fixture
async def new_node() -> AsyncIterator[Any]:
    """Makes Pyrlang nodes with unique names and destroys them afterwards."""
    nodes: list[Node] = []

    def make(**node_args: Any) -> Node:
        node = Node(node_name=unique_name("py"), cookie=COOKIE, **node_args)
        nodes.append(node)
        return node

    try:
        yield make
    finally:
        for node in nodes:
            node.destroy()


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "hidden, pieces",
    [
        # EPMD_ALIVE2_X_RESP (118) with a 32-bit creation, in three segments
        pytest.param(False, [b"\x76", b"\x00\x00\x01", b"\x02\x03"], id="visible-118"),
        # EPMD_ALIVE2_RESP (121) with a 16-bit creation
        pytest.param(True, [b"\x79\x00\x00\x02"], id="hidden-121"),
    ],
)
async def test_registration_request_and_reply(
    monkeypatch: pytest.MonkeyPatch, new_node: Any, hidden: bool, pieces: list[bytes]
) -> None:
    """What the node sends to register: ``120, Port:16, NodeType, Protocol,
    Highest:16, Lowest:16, Nlen:16, Name, Elen:16``; both reply forms are
    understood, however the bytes are split."""
    async with fake_epmd(monkeypatch, alive=pieces) as epmd:
        node = new_node(hidden=hidden)
        await asyncio.wait_for(node.wait_started(), TIMEOUT)
        alive = node.node_name_.split("@")[0].encode("ascii")
        assert epmd.requests == [
            struct.pack(
                ">BHBBHHH",
                120,
                node.dist_.in_port_,
                72 if hidden else 77,
                0,
                6,
                6,
                len(alive),
            )
            + alive
            + b"\x00\x00"
        ]


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "pieces",
    [
        pytest.param([b"\x76\x01"], id="118-result-1"),
        pytest.param([b"\x79\x01"], id="121-result-1"),
        pytest.param([b"\x77\x00\x00\x00\x00\x01"], id="wrong-tag"),
        pytest.param([b"\x76\x00\x00"], id="creation-cut"),
        pytest.param([], id="closed-without-reply"),
    ],
)
async def test_registration_refused(
    monkeypatch: pytest.MonkeyPatch, new_node: Any, pieces: list[bytes]
) -> None:
    async with fake_epmd(monkeypatch, alive=pieces):
        node = new_node()
        with pytest.raises(EPMDConnectionError):
            await asyncio.wait_for(node.wait_started(), TIMEOUT)


@pytest.mark.asyncio
async def test_epmd_does_not_answer(
    monkeypatch: pytest.MonkeyPatch, new_node: Any
) -> None:
    """An EPMD that accepts and stays silent is given up after a timeout."""
    async with fake_epmd(monkeypatch, hang=True):
        node = new_node()
        with pytest.raises(EPMDConnectionError, match="did not answer"):
            await asyncio.wait_for(node.wait_started(), TIMEOUT)


@pytest.mark.asyncio
async def test_no_epmd_running(monkeypatch: pytest.MonkeyPatch, new_node: Any) -> None:
    """Without an EPMD the node reports it at once; with ``epmd=False`` it
    starts all the same."""
    monkeypatch.setenv("ERL_EPMD_PORT", str(_free_port()))
    started = time.monotonic()
    with pytest.raises(EPMDConnectionError, match="epmd -daemon"):
        await new_node().wait_started()
    assert time.monotonic() - started < 4.0


@pytest.mark.asyncio
async def test_node_without_epmd(
    monkeypatch: pytest.MonkeyPatch, new_node: Any
) -> None:
    """With ``epmd=False`` a node starts where no EPMD runs; a node it is
    not connected to cannot be found."""
    monkeypatch.setenv("ERL_EPMD_PORT", str(_free_port()))
    node = new_node(epmd=False)
    await node.wait_started()
    with pytest.raises(NodeException, match="Node.connect"):
        await node.send(None, (Atom("other@127.0.0.1"), Atom("x")), 1)


def _port2_resp(port: int, name: bytes, highest: int = 6, lowest: int = 6) -> bytes:
    """``119, 0, PortNo:16, NodeType, Protocol, Highest:16, Lowest:16,
    Nlen:16, Name``"""
    head = struct.pack(">BBHBBHHH", 119, 0, port, 77, 0, highest, lowest, len(name))
    return head + name


# A node at port 4321 with two bytes of Extra.
_FOUND_WITH_EXTRA = _port2_resp(4321, b"abc") + b"\x00\x02xy"


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "pieces, expected",
    [
        pytest.param(
            [_port2_resp(4321, b"abc") + b"\x00\x00"], ("127.0.0.1", 4321), id="found"
        ),
        pytest.param(
            [_FOUND_WITH_EXTRA[i:j] for i, j in ((0, 1), (1, 3), (3, 13), (13, 99))],
            ("127.0.0.1", 4321),
            id="found-in-segments-with-extra",
        ),
        pytest.param(
            [_port2_resp(4321, b"abc") + b"\x00\x01Xmore"],
            ("127.0.0.1", 4321),
            id="bytes-after-extra",
        ),
        pytest.param([_port2_resp(4321, b"abc")], ("127.0.0.1", 4321), id="no-extra"),
        pytest.param([b"\x77\x01"], None, id="unknown-node"),
    ],
)
async def test_port_query(
    monkeypatch: pytest.MonkeyPatch,
    pieces: list[bytes],
    expected: tuple[str, int] | None,
) -> None:
    async with fake_epmd(monkeypatch, port=pieces) as epmd:
        assert await EPMDClient.query_node("abc@127.0.0.1") == expected
        assert epmd.requests == [b"\x7aabc"]  # EPMD_PORT2_REQ, Name


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "pieces",
    [
        pytest.param([], id="empty"),
        pytest.param([b"\x77"], id="tag-only"),
        pytest.param([b"\x76\x00" + _port2_resp(1, b"abc")[2:]], id="wrong-tag"),
        pytest.param([_port2_resp(1, b"abc")[:7]], id="cut-in-fixed-part"),
        pytest.param([_port2_resp(1, b"abc")[:-1]], id="cut-in-name"),
        pytest.param([_port2_resp(1, b"abc") + b"\x00\x05xy"], id="cut-in-extra"),
        pytest.param([_port2_resp(1, b"abc", 5, 5)], id="version-5-only"),
        pytest.param([bytes(70000)], id="overlong"),
    ],
)
async def test_port_query_bad_reply(
    monkeypatch: pytest.MonkeyPatch, new_node: Any, pieces: list[bytes]
) -> None:
    """A malformed answer is an ``EPMDConnectionError`` for a direct query
    and for a send to that node."""
    async with fake_epmd(monkeypatch, port=pieces):
        with pytest.raises(EPMDConnectionError):
            await EPMDClient.query_node("abc@127.0.0.1")
        node = new_node()
        await asyncio.wait_for(node.wait_started(), TIMEOUT)
        with pytest.raises(EPMDConnectionError):
            await node.send(None, (Atom("abc@127.0.0.1"), Atom("x")), 1)


@pytest.mark.asyncio
async def test_port_query_unreachable(monkeypatch: pytest.MonkeyPatch) -> None:
    """No EPMD on the host, a host that does not resolve, a silent EPMD:
    each is an error, none blocks."""
    monkeypatch.setenv("ERL_EPMD_PORT", str(_free_port()))
    with pytest.raises(EPMDConnectionError, match="Cannot reach"):
        await EPMDClient.query_node("abc@127.0.0.1")
    with pytest.raises(EPMDConnectionError):
        await EPMDClient.query_node("abc@no-such-host.invalid")
    async with fake_epmd(monkeypatch, hang=True):
        with pytest.raises(EPMDConnectionError, match="No answer"):
            await EPMDClient.query_node("abc@127.0.0.1")


@pytest.mark.asyncio
@pytest.mark.parametrize("name", ["abc", "abc@", "@host", "a@b@c", ""])
async def test_port_query_bad_name(name: str) -> None:
    with pytest.raises(EPMDClientError):
        await EPMDClient.query_node(name)
