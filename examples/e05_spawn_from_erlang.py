"""Let Erlang spawn Python processes.

1. ``python examples/e05_spawn_from_erlang.py`` (runs until interrupted)
2. ``erl -name erl@127.0.0.1 -setcookie COOKIE``
3. In the Erlang shell::

       Pid = spawn('py@127.0.0.1', workers, doubler, [self()]).
       Pid ! 21.
       flush().

   prints ``Shell got 42``. ``spawn_link``, ``spawn_monitor`` and
   ``spawn_request`` work the same way.
"""

import asyncio
from typing import Any

from term import Pid

from pyrlang.node import Node
from pyrlang.process import Process


class Doubler(Process):
    """Sends twice each number it gets to the process that asked for it."""

    def __init__(self, reply_to: Pid) -> None:
        super().__init__()
        self.reply_to = reply_to

    def handle_one_inbox_message(self, msg: Any) -> None:
        if isinstance(msg, int):
            self.get_node().send_nowait(
                sender=self.pid_, receiver=self.reply_to, message=2 * msg
            )


async def main(node_name: str = "py@127.0.0.1", cookie: str = "COOKIE") -> None:
    node = Node(node_name=node_name, cookie=cookie)
    try:
        await node.wait_started()
        # spawn(Node, workers, doubler, Args) calls Doubler(*Args).
        node.register_spawnable("workers", "doubler", Doubler)
        await asyncio.Event().wait()  # serve until cancelled
    finally:
        node.destroy()


if __name__ == "__main__":
    try:
        asyncio.run(main())
    except KeyboardInterrupt:
        pass
