"""The second Pyrlang node of the stress tests (plan step PYRL-22), in its
own OS process.

    python py_peer.py --name N@127.0.0.1 --cookie C --seed S
                      [--codec native|python] [--net-ticktime 8]

The node registers in the EPMD given by ``ERL_EPMD_PORT``, starts the
processes of ``stress_procs.py`` and prints ``READY <node name>``. Erlang
drives it from then on. For each input line ``blocks`` it prints ``BLOCKS
<n>``, the memory blocks Python has allocated (``sys.getallocatedblocks()``
after a garbage collection; PYRL-23 checks for leaks with it). When its
standard input closes it prints one line ``REPORT <json>`` (codec in use,
ERROR records of the ``pyrlang`` loggers, calls to the event loop's
exception handler) and exits.

``--codec python`` blocks the native codec before ``term`` is imported, so
that one test run mixes both codec implementations.
"""

import argparse
import asyncio
import gc
import json
import logging
import sys
from typing import Any


# Collects ERROR records of the pyrlang loggers.
class _Errors(logging.Handler):
    def __init__(self) -> None:
        super().__init__(level=logging.ERROR)
        self.messages_: list[str] = []

    def emit(self, record: logging.LogRecord) -> None:
        self.messages_.append("%s: %s" % (record.name, record.getMessage()[:500]))


async def _run(args: argparse.Namespace) -> dict[str, Any]:
    import stress_procs
    from term import codec

    from pyrlang.node import Node

    loop = asyncio.get_running_loop()
    loop_errors: list[str] = []

    def on_exception(_loop: asyncio.AbstractEventLoop, context: dict[str, Any]) -> None:
        loop_errors.append(
            str(context.get("message")) + " " + repr(context.get("exception"))
        )

    loop.set_exception_handler(on_exception)
    errors = _Errors()
    logging.getLogger("pyrlang").addHandler(errors)

    node = Node(args.name, args.cookie, net_ticktime=args.net_ticktime)
    try:
        await node.wait_started()
        stress_procs.install(node, args.seed, args.codec)
        print("READY", node.node_name_, flush=True)
        # Until the test closes our standard input.
        while line := await asyncio.to_thread(sys.stdin.readline):
            if line.strip() == "blocks":
                gc.collect()
                print("BLOCKS", sys.getallocatedblocks(), flush=True)
    finally:
        node.destroy()
    return {
        "codec": codec.co_impl.__name__,
        "errors": errors.messages_,
        "loop_errors": loop_errors,
    }


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--name", required=True)
    parser.add_argument("--cookie", required=True)
    parser.add_argument("--seed", type=int, required=True)
    parser.add_argument("--codec", choices=["native", "python"], default="native")
    parser.add_argument("--net-ticktime", type=float, default=8.0)
    args = parser.parse_args()
    if args.codec == "python":
        # term.codec falls back to the Python codec when this import fails.
        sys.modules["term.native_codec_impl"] = None  # type: ignore[assignment]  # blocks the import
    report = asyncio.run(_run(args))
    print("REPORT", json.dumps(report), flush=True)


if __name__ == "__main__":
    main()
