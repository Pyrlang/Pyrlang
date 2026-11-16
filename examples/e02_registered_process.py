"""A Python process with a registered name that answers messages.

1. ``python examples/e02_registered_process.py`` (runs until interrupted)
2. ``erl -name erl@127.0.0.1 -setcookie COOKIE``
3. In the Erlang shell::

       {my_process, 'py@127.0.0.1'} ! {self(), <<"hi">>}.
       flush().

   prints ``Shell got {echo,<<"hi">>}``.

While the node runs, Erlang can also call Python functions on it::

       rpc:call('py@127.0.0.1', math, sqrt, [16.0]).
"""

import asyncio
from typing import Any

from term import Atom

from pyrlang.node import Node
from pyrlang.process import Process


class MyProcess(Process):
    def __init__(self) -> None:
        super().__init__()
        self.get_node().register_name(self, Atom("my_process"))

    def handle_one_inbox_message(self, msg: Any) -> None:
        # A message carries no sender: Erlang puts self() into the message.
        if isinstance(msg, tuple) and len(msg) == 2:
            sender, text = msg
            self.get_node().send_nowait(
                sender=self.pid_, receiver=sender, message=(Atom("echo"), text)
            )


async def main(node_name: str = "py@127.0.0.1", cookie: str = "COOKIE") -> None:
    node = Node(node_name=node_name, cookie=cookie)
    try:
        await node.wait_started()
        MyProcess()
        await asyncio.Event().wait()  # serve until cancelled
    finally:
        node.destroy()


if __name__ == "__main__":
    try:
        asyncio.run(main())
    except KeyboardInterrupt:
        pass
