"""Monitor an Erlang process and link to another from Python.

1. ``erl -name erl@127.0.0.1 -setcookie COOKIE``
2. In the Erlang shell::

       register(shell, self()).
       Sleep = fun() -> receive stop -> ok end end.
       Monitored = spawn(Sleep), Linked = spawn(Sleep).

3. ``python examples/e04_link_monitor.py``, which asks ``shell`` for pids.
4. In the Erlang shell::

       receive {pids_please, Py} -> Py ! {Monitored, Linked} end.
       exit(Monitored, kill), exit(Linked, some_reason).

   The Python side prints the ``DOWN`` message of the monitor and the exit
   reason that reached the linked process.
"""

import asyncio
from typing import Any

from term import Atom

from pyrlang.node import Node
from pyrlang.process import Process


class Watcher(Process):
    """Collects what arrives; ``exit`` runs when an exit signal ends it."""

    def __init__(self) -> None:
        super().__init__()
        self.messages: asyncio.Queue[Any] = asyncio.Queue()
        self.exit_reason: asyncio.Future[Any] = asyncio.Future()

    def handle_one_inbox_message(self, msg: Any) -> None:
        self.messages.put_nowait(msg)

    def exit(self, reason: Any = None) -> None:
        if not self.exit_reason.done():
            self.exit_reason.set_result(reason)
        super().exit(reason)


async def main(
    node_name: str = "py@127.0.0.1",
    peer: str = "erl@127.0.0.1",
    cookie: str = "COOKIE",
) -> tuple[Any, Any]:
    node = Node(node_name=node_name, cookie=cookie)
    try:
        await node.wait_started()
        monitoring, linking = Watcher(), Watcher()
        await node.send(
            sender=monitoring.pid_,
            receiver=(Atom(peer), Atom("shell")),
            message=(Atom("pids_please"), monitoring.pid_),
        )
        monitored, linked = await monitoring.messages.get()

        # When the monitored process ends, the monitoring one gets
        # ('DOWN', Reference, 'process', Pid, Reason) as a message.
        node.monitor_process(origin_pid=monitoring.pid_, target=monitored)
        # A link is symmetric: when either process ends with a reason other
        # than normal, the other one gets an exit signal and ends too.
        await node.link(linking.pid_, linked)

        down = await monitoring.messages.get()
        print("monitor:", down)
        reason = await linking.exit_reason
        print("link: exited with", reason)
        return down, reason
    finally:
        node.destroy()


if __name__ == "__main__":
    asyncio.run(main())
