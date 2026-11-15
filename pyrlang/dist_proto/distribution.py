# Copyright 2018, Erlang Solutions Ltd, and S2HC Sweden AB
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
# http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

"""Distribution class is a separate running Task which owns its TCP connection."""

import asyncio
import logging
import secrets
import sys
from typing import Optional, cast

import pyrlang
from pyrlang.dist_proto import DistClientProtocol
from pyrlang.dist_proto.epmd_client import EPMDClient
from pyrlang.errors import (
    DistributionError,
    NodeException,
    SimultaneousConnectError,
)
from pyrlang.node_db import NodeDB

LOG = logging.getLogger(__name__)

node_db = NodeDB()

# Creations 0..3 are not used: 0 was a wildcard before OTP 25 and is
# forbidden since, 1..3 are the old 2-bit values (erl_interface avoids them
# too, and distribution_SUITE:creation_selection expects 4..2^32-1).
MIN_CREATION = 4
MAX_CREATION = 0xFFFFFFFF


def new_creation() -> int:
    """A random creation for one incarnation of a node."""
    return MIN_CREATION + secrets.randbelow(MAX_CREATION - MIN_CREATION + 1)


# Seconds a connection setup may take: OTP's kernel parameter net_setuptime
# has the same default.
SETUP_TIME = 7.0


class ErlangDistribution:
    """Implements network part of the EPMD registration and Erlang dist_proto
    protocol.
    """

    def __init__(
        self,
        node_name: str,
        hidden: bool = False,
        use_epmd: bool = True,
        dist_port: int = 0,
        dynamic_host: Optional[str] = None,
    ) -> None:
        """:param hidden: register in EPMD as a hidden node (type 72)
        :param use_epmd: register in EPMD and ask it where other nodes are
        :param dist_port: port to listen on; 0 picks a free one
        :param dynamic_host: the host of a node that has no name yet: the
            first node it connects to names it. Such a node neither listens
            nor registers in EPMD (as OTP: dist_listen is false)
        """
        self.node_name_ = node_name
        """ Node name, a string. """

        self.dynamic_ = dynamic_host is not None
        """ The node got, or will get, its name from another node. """

        self.name_pending_ = dynamic_host is not None
        """ The node has no name yet. """

        self.host_ = dynamic_host or node_name.partition("@")[2]
        """ The host part of the node name. """

        self.naming_lock_ = asyncio.Lock()
        """ One connection setup at a time while the node has no name. """

        self.hidden_ = hidden
        self.use_epmd_ = use_epmd
        self.dist_port_ = dist_port

        self.creation_ = new_creation()
        """ Creation of this incarnation of the node, part of every pid and
            reference it makes and of its handshake messages. Chosen here,
            before the first process exists, and never 0; the creation EPMD
            hands out later is not used (as for erl_interface nodes).
        """

        self.in_port_: Optional[int] = None
        self.in_srv_: Optional[asyncio.AbstractServer] = None
        self.epmd_ = EPMDClient()
        self.n_connect_tries_ = 5

        self.serve_task_: Optional[asyncio.Task[None]] = None
        """ Runs run_dist_server; cancelled when the node stops. """

        self.connecting_: dict[str, asyncio.Task[bool]] = {}
        """ Connection setups this node started, by peer name; everyone who
            wants that peer awaits the same task. """

        self.pending_out_: dict[str, DistClientProtocol] = {}
        """ Outgoing connections whose handshake is not finished, by peer. """

        self.superseded_: set[str] = set()
        """ Peers whose own connection to us was preferred over our setup
            (simultaneous connect). """

    async def start_server(self) -> None:
        """Start listening for incoming connections."""
        # Create handler using make_handler_in helper
        # proto_kwargs = {"node_name": node_name}

        from pyrlang.dist_proto.server import DistServerProtocol

        self.in_srv_ = await asyncio.get_running_loop().create_server(
            host="0.0.0.0",
            port=self.dist_port_,
            protocol_factory=lambda: DistServerProtocol(self.node_name_),
        )
        self.in_port_ = self.in_srv_.sockets[0].getsockname()[1]
        LOG.info("Listening for dist connections on port %s", self.in_port_)

    async def start_distribution(self) -> bool:
        """Start listening for other nodes and, unless the node does not use
        EPMD, register in the local EPMD.

        :raises OSError: the listening port is in use
        :raises EPMDConnectionError: EPMD cannot be reached or refuses the
            node name
        """
        if self.dynamic_:
            return True
        await self.start_server()
        if self.use_epmd_:
            await self.epmd_.connect()
            await self.epmd_.alive2(self)
        self.serve_task_ = asyncio.get_running_loop().create_task(
            self.run_dist_server()
        )
        return True

    async def run_dist_server(self) -> None:
        if sys.version_info.minor < 7:
            # pre 3.7 the server starts accepting calls directly
            # so this step can be ignored.
            # TODO: investigate if this could cause errors, since we're
            #  accepting connections before registering with epmd
            return
        # start_distribution calls start_server first, which sets in_srv_.
        srv = cast(asyncio.AbstractServer, self.in_srv_)
        async with srv:
            await srv.serve_forever()

    def disconnect_epmd(self) -> None:
        """Finish EPMD connection, this will remove the node from the list of
        available nodes on EPMD
        """
        if self.serve_task_ is not None:
            self.serve_task_.cancel()
            self.serve_task_ = None
        if self.in_srv_ is not None:
            self.in_srv_.close()
        self.epmd_.close()

    def destroy(self) -> None:
        LOG.info("Stopping dist service")
        for task in self.connecting_.values():
            task.cancel()
        self.connecting_.clear()
        for proto in self.pending_out_.values():
            proto.destroy()
        self.pending_out_.clear()
        self.disconnect_epmd()
        del self.epmd_

    async def connect_to_node(
        self,
        local_node: str,
        remote_node: str,
        address: Optional[tuple[str, int]] = None,
    ) -> bool:
        """Query EPMD where is the node, connect and run the handshake.
        Concurrent calls for one node share one connection setup.

        :param local_node: name of the local Erlang Node object
        :param remote_node: String with node 'name@ip'
        :param address: host and port of the node, if known; EPMD is not
            asked then
        :return: True once the connection is established; False if EPMD does
            not know the node
        :raises DistributionError: the handshake failed or timed out
        :raises EPMDConnectionError: the node's EPMD cannot be asked
        :raises NodeException: this node does not use EPMD and no address
            was given
        """
        task = self.connecting_.get(remote_node)
        if task is None:
            task = asyncio.get_running_loop().create_task(
                self._connect(local_node, remote_node, address)
            )
            self.connecting_[remote_node] = task
            task.add_done_callback(lambda done: self._connect_done(remote_node, done))
        # Shielded: one caller giving up must not end the setup for the others.
        return await asyncio.shield(task)

    def _connect_done(self, remote_node: str, task: "asyncio.Task[bool]") -> None:
        if self.connecting_.get(remote_node) is task:
            del self.connecting_[remote_node]
        if not task.cancelled():
            task.exception()  # seen here, in case every caller gave up

    async def _connect(
        self, local_node: str, remote_node: str, address: Optional[tuple[str, int]]
    ) -> bool:
        """One connection setup; see :py:meth:`connect_to_node`."""
        if self.name_pending_:
            # The first connection names the node; others wait for the name.
            async with self.naming_lock_:
                return await self._connect_now(remote_node, address)
        return await self._connect_now(remote_node, address)

    async def _connect_now(
        self, remote_node: str, address: Optional[tuple[str, int]]
    ) -> bool:
        # The node's own name may have changed since the caller looked.
        local_node = self.node_name_
        node = node_db.get(local_node)
        try:
            query_result = address
            if query_result is None:
                if not self.use_epmd_:
                    raise NodeException(
                        "Node %s is not connected and this node does not use "
                        "EPMD: connect with Node.connect(name, host, port)"
                        % remote_node
                    )
                query_result = await EPMDClient.query_node(remote_node)
            if query_result is None:
                # Connection to node failed, node is not known
                return False
            if remote_node not in self.superseded_:
                host, port = query_result
                if await self._handshake(local_node, remote_node, host, port):
                    return True
            # The peer connected to us at the same moment and that connection
            # is the one to use.
            if await node.wait_dist_node(remote_node, SETUP_TIME):
                return True
            raise SimultaneousConnectError(
                "Simultaneous connect with %s: our attempt was dropped and "
                "the peer's connection did not come up" % remote_node
            )
        finally:
            self.superseded_.discard(remote_node)

    async def _handshake(
        self, local_node: str, remote_node: str, host: str, port: int
    ) -> bool:
        """Connect and wait for the handshake.

        :return: False if the attempt lost a simultaneous connect
        """
        proto = DistClientProtocol(node_name=local_node, peer_name=remote_node)
        self.pending_out_[remote_node] = proto
        try:
            await asyncio.get_running_loop().create_connection(
                lambda: proto, host=host, port=port
            )
            await asyncio.wait_for(asyncio.shield(proto.handshake_done_), SETUP_TIME)
            return True
        except SimultaneousConnectError:
            return False
        except TimeoutError:
            raise DistributionError(
                "Handshake with %s took more than %s s" % (remote_node, SETUP_TIME)
            )
        except OSError as e:
            raise DistributionError("Cannot connect to %s: %s" % (remote_node, e))
        finally:
            if self.pending_out_.get(remote_node) is proto:
                del self.pending_out_[remote_node]
            if proto.state_ != proto.CONNECTED:
                proto.destroy()

    def accept_pending(self, peer_name: str) -> str:
        """Decide what an incoming connection from ``peer_name`` is told
        while this node may be connecting to that peer itself, as
        ``net_kernel`` does for ``accept_pending``.

        :return: the status to send: ``ok``, ``ok_simultaneous`` (our own
            attempt is dropped) or ``nok`` (our attempt goes on, the incoming
            connection must be closed)
        """
        if peer_name not in self.connecting_:
            return "ok"
        proto = self.pending_out_.get(peer_name)
        # Our name is on its way to the peer and is the greater one: ours wins.
        if proto is not None and proto.is_pending() and self.node_name_ > peer_name:
            return "nok"
        self.superseded_.add(peer_name)
        if proto is not None:
            proto.abandon()
        return "ok_simultaneous"


__all__ = ["ErlangDistribution"]
