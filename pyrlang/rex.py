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
import logging
import traceback
from typing import Any

from term.atom import Atom
from term.basetypes import Term

from pyrlang import pattern_match
from pyrlang.gen.decorators import call, cast, info
from pyrlang.gen.gen_server import GenServer

LOG = logging.getLogger(__name__)


class Rex(GenServer):
    def __init__(self) -> None:
        super().__init__()
        self.get_node().register_name(self, Atom("rex"))

    # RPC results are whatever the called Python function returns, hence Any.
    @call(1, pattern_match.always_match)
    async def handle_call(self, msg: Any) -> Any:
        if type(msg) != tuple or len(msg) != 5 or msg[0] != Atom("call"):
            LOG.error("rex unknown call msg: %s", msg)
            return
        return act_on_msg(msg)

    @cast(1, pattern_match.always_match)
    async def handle_cast(self, msg: Any) -> None:
        if type(msg) != tuple or len(msg) != 5 or msg[0] != Atom("cast"):
            LOG.error("rex unknown cast msg: %s", msg)
            return
        act_on_msg(msg)

    @info(1, pattern_match.always_match)
    async def handle_info(self, msg: Any) -> None:
        # For {Pid, 'features_request'} we reply with {features_reply, node(), [erpc]}
        if type(msg) == tuple and len(msg) == 2 and msg[1] == Atom("features_request"):
            node = self.get_node()
            reply = (Atom("features_reply"), node.node_name_, [Atom("erpc")])
            sender = msg[0]
            LOG.info(f"Responding to {sender} with features {reply}")
            return await node.send(None, sender, reply)

        LOG.error(f"rex unhandled info msg: {msg}")
        return None


def act_on_msg(msg: tuple[Any, ...]) -> Any:
    mod = msg[1]
    fun = msg[2]
    args = msg[3]
    return execute(mod, fun, args)


def execute(mod: str, fun: str, args: list[Term], traceback_depth: int = 5) -> Any:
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
