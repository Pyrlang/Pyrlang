"""Send one message from Python to a registered Erlang process.

1. ``erl -name erl@127.0.0.1 -setcookie COOKIE``
2. In the Erlang shell: ``register(shell, self()).``
3. ``python examples/e01_send_to_erlang.py``
4. In the Erlang shell: ``flush().`` prints ``Shell got hello``.
"""

import asyncio

from term import Atom

from pyrlang.node import Node


async def main(
    node_name: str = "py@127.0.0.1",
    peer: str = "erl@127.0.0.1",
    cookie: str = "COOKIE",
) -> None:
    # A node is created inside a running event loop.
    node = Node(node_name=node_name, cookie=cookie)
    try:
        # Listening, and registered in EPMD.
        await node.wait_started()
        # The connection is made by the first message to that node. A
        # registered name on another node is addressed as (Node, Name).
        await node.send(
            sender=None,
            receiver=(Atom(peer), Atom("shell")),
            message=Atom("hello"),
        )
    finally:
        node.destroy()


if __name__ == "__main__":
    asyncio.run(main())
