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

"""Example of how to inherit from GenServer:

.. code-block:: python

    class MyProcess(GenServer):
        def __init__(self, node) -> None:
            GenServer.__init__(self, node, accepted_calls=['hello'])

        def hello(self):
            return self.pid_
"""

import asyncio
import logging
from typing import Any, Callable, Optional

from term import Atom, Pid
from term.basetypes import Term

from pyrlang.pattern_match import Match, Pattern
from pyrlang.process import Process

LOG = logging.getLogger(__name__)


def _atom_match_factory(atom: Atom) -> Callable[[Any], bool]:
    """
    Creates and returns a function closure, which takes 1 parameter and checks whether it
    is a tuple and its first element is equal to the given Atom()
    """

    def simple_match(msg: Any) -> bool:
        return type(msg) == tuple and len(msg) > 0 and msg[0] == atom

    return simple_match


class GenServerMeta(type):
    """
    Meta class for GenServer

    Looks for functions that have been decorated and adds them to
    match functions
    """

    def __init__(
        cls, name: str, bases: tuple[type, ...], nmspc: dict[str, Any]
    ) -> None:
        super().__init__(name, bases, nmspc)

        never_match = [(lambda x: False, lambda x: None)]
        cls._call_match = Match(never_match)
        cls._cast_match = Match(never_match)
        cls._info_match = Match(never_match)

        patterns: dict[str, list[tuple[Any, Pattern]]] = {
            "call": [],
            "cast": [],
            "info": [],
        }
        for attr in nmspc.values():
            cls._maybe_add_pattern(attr, patterns)

        for handler_type, type_patterns in patterns.items():
            cls._finalize_match(handler_type, type_patterns)

    def _finalize_match(
        cls, handler_type: str, type_patterns: list[tuple[Any, Pattern]]
    ) -> None:
        if not type_patterns:
            return

        attr_name = f"_{handler_type}_match"
        type_patterns.sort(key=lambda tp: tp[0])
        m = Match([tp[1] for tp in type_patterns])
        setattr(cls, attr_name, m)

    @staticmethod
    def _maybe_add_pattern(
        attr: Any, patterns: dict[str, list[tuple[Any, Pattern]]]
    ) -> None:
        """
        add functions pattern to res (no return but side effects)
        :param attr: attr that might be added
        :param patterns: the dict of lists that we add patterns to
        :return: None
        """
        handler_type = getattr(attr, "_gen_handler", False)

        if not handler_type:
            return
        if handler_type not in ["call", "cast", "info"]:
            raise AttributeError(f"unknown handler type {handler_type}")

        o = attr._gen_order
        p = attr._gen_pattern
        LOG.debug(f"adding {handler_type} {attr} with pattern {p}")
        patterns[handler_type].append((o, p))


class GenServer(Process, metaclass=GenServerMeta):
    """A process that answers ``gen_server:call`` and ``gen_server:cast``
    from Erlang and from Python.

    Subclass it and mark handler methods with the decorators of
    :py:mod:`pyrlang.gen.decorators`: ``@call(order, pattern)``,
    ``@cast(order, pattern)`` and ``@info(order, pattern)``. A request goes
    to the handler with the lowest ``order`` whose ``pattern`` (a function
    of the request) is true. What a ``call`` handler returns is the reply."""

    # Set on each class by GenServerMeta.
    _call_match: Match
    _cast_match: Match
    _info_match: Match

    def __init__(self) -> None:
        self.state = "init"
        super().__init__()

        self.__timeout_coro: Optional[asyncio.TimerHandle] = None

        call_match = _atom_match_factory(Atom("$gen_call"))
        cast_match = _atom_match_factory(Atom("$gen_cast"))
        self._match = Match(
            [
                (call_match, self._match_handle_call),
                (cast_match, self._match_handle_cast),
                (None, self._match_handle_info),  # always match
            ]
        )

    def _timeout(self) -> None:
        """Internal function see `timeout`"""
        self.inbox_.put_nowait(Atom("timeout"))

    def timeout(self, seconds: Optional[float] = None) -> None:
        """
        set the gen_server timeout, will generate inbox `Atom('timeout')`
        :param seconds:
        :return:
        """
        if self.__timeout_coro:
            self.__timeout_coro.cancel()
        if seconds is None:
            return
        e = self.get_node().get_loop()
        self.__timeout_coro = e.call_later(seconds, self._timeout)

    async def process_loop(self) -> None:
        """Polls inbox in an endless loop.
        .. note::

            This will not be executed if the process was constructed with
            ``passive=True`` (the default). Passive processes should read
            their inbox directly from ``self.inbox_``.
        """
        self.state = "running"
        while not self.is_exiting_:
            # If any messages have been handled recently, do not sleep
            # Else if no messages, sleep for some short time
            msg = await self.receive()
            if type(msg) != tuple or len(msg) != 2:
                continue

            fun, args = msg
            # todo: make this if thing in meta class so that we only evaluate
            #       this once
            if asyncio.iscoroutinefunction(fun):
                # since fun will be returned by a function that only have access
                # to the Class rather than the instance, we have to send `self`
                # as an argument
                await fun(self, args)
            else:
                fun(self, args)

        LOG.debug("Process %s process_loop stopped", self.pid_)
        self.state = "exiting"

    async def _match_handle_call(self, msg: Any) -> Any:
        p = self._call_match(msg[2])
        if not p:
            LOG.debug(f"handle_call: no matched function found for {self}")
            return
        return await p.on_match_success(msg)

    async def _match_handle_cast(self, msg: Any) -> Any:
        p = self._cast_match(msg[1])
        if not p:
            LOG.debug(f"handle_cast: no matched function found for {self}")
            return
        return await p.on_match_success(msg)

    async def _match_handle_info(self, msg: Any) -> Any:
        p = self._info_match(msg)
        if not p:
            LOG.debug(f"handle_info: no matched function found for {self}")
            return
        return await p.on_match_success(msg)


class GenServerInterface(object):
    """
    Class that implements an interface for gen_servers

    This class is intended to be used in `Process` instances where
    gen_server behaviour interaction is necessary.

    in a raw form this class is initiated with the calling process instance and
    the pid of the destination process, then you can make calls and cast:

        gsi = GenServerInterface(some_process, remote_pid)
        await gsi.call(call_request)
        await gsi.cast(cast_request)
        gsi.cast_nowait(other_cast_request)

    If you want to create an interface you override this class and implement
    the functions, hiding the gen_server methods, just like in erlang
    """

    def __init__(self, calling_process: Process, destination_pid: Pid) -> None:
        self._calling_process = calling_process
        self._destination_pid = destination_pid
        self._node = calling_process.get_node()

    async def _do_call(
        self, label: Atom, request: Any, timeout: Optional[float]
    ) -> Any:
        calling_pid = self._calling_process.pid_
        m_ref = self._node.monitor_process(calling_pid, self._destination_pid)
        msg = (label, (calling_pid, m_ref), request)
        await self._node.send(calling_pid, self._destination_pid, msg)

        def pattern(in_msg: Any) -> bool:
            if type(in_msg) != tuple:
                return False
            if len(in_msg) != 2:
                return False
            if in_msg[0] != m_ref:
                return False
            return True

        match = Match([(pattern, lambda x: x[1])])
        res = await self._calling_process.receive(match, timeout)
        await self._node.demonitor_process(calling_pid, self._destination_pid, m_ref)
        return res

    async def call(self, request: Any, timeout: Optional[float] = 5) -> Any:
        """``gen_server:call``: send ``request`` and wait for the reply.

        :param timeout: seconds; None waits for ever
        :raises pyrlang.errors.ProcessTimeoutError: no reply in time"""
        return await self._do_call(Atom("$gen_call"), request, timeout)

    async def cast(self, request: Any) -> None:
        """``gen_server:cast``: send ``request``; there is no reply."""
        calling_pid = self._calling_process.pid_
        msg = (Atom("$gen_cast"), request)
        await self._node.send(calling_pid, self._destination_pid, msg)

    def cast_nowait(self, request: Any) -> None:
        """As :py:meth:`cast`, from code that is not a coroutine."""
        self._node.get_loop().create_task(self.cast(request))
