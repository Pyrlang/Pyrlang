"""A Python process that answers ``gen_server:call`` and ``gen_server:cast``.

1. ``python examples/e03_gen_server.py`` (runs until interrupted)
2. ``erl -name erl@127.0.0.1 -setcookie COOKIE``
3. In the Erlang shell::

       Counter = {counter, 'py@127.0.0.1'}.
       gen_server:call(Counter, {add, 5}).    % ok
       gen_server:call(Counter, get).         % 5
       gen_server:cast(Counter, reset).
       gen_server:call(Counter, get).         % 0
"""

import asyncio
from typing import Any

from term import Atom

from pyrlang.gen.decorators import call, cast
from pyrlang.gen.gen_server import GenServer
from pyrlang.node import Node


def _is_add(msg: Any) -> bool:
    return isinstance(msg, tuple) and len(msg) == 2 and msg[0] == Atom("add")


class Counter(GenServer):
    def __init__(self) -> None:
        super().__init__()
        self.count = 0
        self.get_node().register_name(self, Atom("counter"))

    # A request goes to the handler with the lowest number whose pattern
    # (a function of the request) is true, like the clauses of handle_call.
    @call(1, lambda msg: msg == Atom("get"))
    def get(self, msg: Any) -> int:
        return self.count  # the return value is the reply

    @call(2, _is_add)
    def add(self, msg: Any) -> Atom:
        self.count += msg[1]
        return Atom("ok")

    @cast(1, lambda msg: msg == Atom("reset"))
    def reset(self, msg: Any) -> None:
        self.count = 0


async def main(node_name: str = "py@127.0.0.1", cookie: str = "COOKIE") -> None:
    node = Node(node_name=node_name, cookie=cookie)
    try:
        await node.wait_started()
        Counter()
        await asyncio.Event().wait()  # serve until cancelled
    finally:
        node.destroy()


if __name__ == "__main__":
    try:
        asyncio.run(main())
    except KeyboardInterrupt:
        pass
