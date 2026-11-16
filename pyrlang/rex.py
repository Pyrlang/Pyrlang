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
"""The ``rex`` process and the calls of ``rpc`` and ``erpc``."""

import logging
import traceback
from typing import Any

from term.atom import Atom
from term.basetypes import Term

from pyrlang import pattern_match
from pyrlang.gen.decorators import call, cast, info
from pyrlang.gen.gen_server import GenServer

LOG = logging.getLogger(__name__)


# First element of the gen_server calls rex executes.
_CALLS = (Atom("call"), Atom("block_call"))


class Rex(GenServer):
    """The process registered as ``rex``: runs the calls that Erlang makes
    with ``gen_server:call({rex, Node}, {call, M, F, A, GroupLeader})`` and
    ``rpc:block_call``. (``rpc:call`` and ``erpc`` arrive as spawn requests
    and are run by the node.)"""

    def __init__(self) -> None:
        super().__init__()
        self.get_node().register_name(self, Atom("rex"))

    # RPC results are whatever the called Python function returns, hence Any.
    @call(1, pattern_match.always_match)
    async def handle_call(self, msg: Any) -> Any:
        """Run ``{call, Module, Function, Args, GroupLeader}``; the result is
        the reply."""
        # {call, M, F, A, GroupLeader} is what gen_server:call({rex, Node}, ...)
        # callers and old nodes send, {block_call, ...} is rpc:block_call/4.
        # rpc:call/4 does not come here: since OTP 23 it is erpc, a spawn
        # request for erpc:execute_call/4 (see Node.on_spawn_request).
        if type(msg) != tuple or len(msg) != 5 or msg[0] not in _CALLS:
            LOG.error("rex unknown call msg: %s", msg)
            return
        return act_on_msg(msg)

    @cast(1, pattern_match.always_match)
    async def handle_cast(self, msg: Any) -> None:
        """Run ``{cast, Module, Function, Args, GroupLeader}``."""
        if type(msg) != tuple or len(msg) != 5 or msg[0] != Atom("cast"):
            LOG.error("rex unknown cast msg: %s", msg)
            return
        act_on_msg(msg)

    @info(1, pattern_match.always_match)
    async def handle_info(self, msg: Any) -> None:
        """Answer the ``features_request`` of an Erlang ``rex``."""
        # {Pid, features_request}: OTP's rex asks what this one can do. The
        # only feature there is, erpc, is served through spawn requests.
        if type(msg) == tuple and len(msg) == 2 and msg[1] == Atom("features_request"):
            node = self.get_node()
            features = [Atom("erpc")]
            reply = (Atom("features_reply"), Atom(node.node_name_), features)
            sender = msg[0]
            LOG.info(f"Responding to {sender} with features {reply}")
            return await node.send(None, sender, reply)

        LOG.error(f"rex unhandled info msg: {msg}")
        return None


def act_on_msg(msg: tuple[Any, ...]) -> Any:
    """Run the call that a ``rex`` request tuple describes."""
    return apply(msg[1], msg[2], msg[3])


def apply(mod: Any, fun: Any, args: Any) -> Any:
    """Call the Python function ``mod.fun`` with an argument list as it
    came from Erlang; an exception is returned, not raised."""
    # The argument list is a list even when Erlang wrote it as a string
    # ([12, 18] travels as STRING_EXT and is decoded as a str).
    if isinstance(args, str):
        args = [ord(c) for c in args]
    return execute(mod, fun, args)


def execute(mod: str, fun: str, args: list[Term], traceback_depth: int = 5) -> Any:
    """Import ``mod`` and call its ``fun`` with ``args``.

    :param traceback_depth: frames of the traceback attached to an
        exception
    :return: what the function returns, or the exception it raised"""
    try:
        # we use fromlist so we get the deepest module back
        pmod = __import__(mod, fromlist=["no_use"])
        pfun = getattr(pmod, fun)
        return pfun(*args)
    except Exception as e:
        if traceback_depth > 0:
            # Attached for the RPC caller; exceptions have no such attribute.
            setattr(e, "traceback", traceback.format_exc(traceback_depth))
        LOG.exception(
            "got an exception when executing RPC call %s.%s(*%s)", mod, fun, args
        )
        return e


__all__ = ["Rex"]
