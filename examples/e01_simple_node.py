#
# Start a simple node and connect to an Erlang/Elixir node.
# This Pyrlang node will be visible as `py@127.0.0.1`.
#
# 1. Run `make erlshell` or `erl -name erl@127.0.0.1 -setcookie COOKIE`
# 2. In Erlang shell: `erlang:register(shell, self()).`
# 3. In another terminal window: `make example1`
# 4. In Erlang shell: `net_adm:ping('py@127.0.0.1').`
#
# Shell process will receive 'hello' (type `flush().` to see)
#
import logging

from term import Atom

from pyrlang.node import Node

logging.basicConfig(level=logging.INFO)
LOG = logging.getLogger("--- EXAMPLE1 Send to Erlang ---")


async def example_main(node):
    fake_pid = node.register_new_process()

    # To be able to send to Erlang shell by name first give it a registered
    # name: `erlang:register(shell, self()).`
    # To see an incoming message in shell: `flush().`
    LOG.info(
        "Sending to 'shell' at erl@127.0.0.1. "
        "Please switch to Erlang shell and type `flush().` to receive the hello."
    )
    await node.send(
        sender=fake_pid,
        receiver=(Atom("erl@127.0.0.1"), Atom("shell")),
        message=Atom("hello"),
    )
    LOG.info("Done")


def main():
    node = Node(node_name="py@127.0.0.1", cookie="COOKIE")
    ev = node.get_loop()
    ev.create_task(example_main(node))
    LOG.info("Entering the event loop")
    node.run()


if __name__ == "__main__":
    main()
