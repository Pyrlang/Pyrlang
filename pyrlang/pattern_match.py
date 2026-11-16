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
"""Patterns for selective receive and for ``GenServer`` handlers."""

import inspect
import logging
from typing import Any, Awaitable, Callable, Literal, Optional, Sequence, Union

from term.basetypes import Term

LOG = logging.getLogger(__name__)

MatchFnType = Callable[[Term], bool]
MatchHandlerFnType = Callable[[Term], Awaitable[Any]]

# What Pattern accepts in practice: messages are decoded Erlang terms, matchers
# are judged by truthiness, and on_match_success awaits whatever the handler
# returns. Hence Any.
_AnyFn = Callable[[Any], Any]
# (match_fun, match_success_fun) as accepted by Match(patterns=...)
_PatternSpec = tuple[Optional[_AnyFn], Optional[_AnyFn]]


def _make_pattern(p: Union["Pattern", _PatternSpec]) -> "Pattern":
    if isinstance(p, Pattern):
        return p
    return Pattern(*p)


def always_match(_: Term) -> bool:
    """A pattern function that accepts every message."""
    return True


def handle_do_nothing(data: Term) -> Term:
    """A handler that returns the message unchanged."""
    return data


class Pattern(object):
    """
    A pattern is a pair of matcher function, and an async handler function. Matcher will be
    checked with the incoming message, and if it returned True, the async handler will be invoked.
    This is typically done in the process receive handler, but potential uses are not limited to it.
    """

    def __init__(
        self,
        match_fun: Optional[_AnyFn] = None,
        match_success_fun: Optional[_AnyFn] = None,
    ) -> None:
        if not match_fun:
            match_fun = always_match
        elif not callable(match_fun):
            raise AttributeError(f"match fun {match_fun} not callable")

        if not match_success_fun:
            match_success_fun = handle_do_nothing
        elif not callable(match_success_fun):
            raise AttributeError(f"run fun {match_success_fun} not callable")

        self._match_fun: _AnyFn = match_fun
        self._match_success_fun: _AnyFn = match_success_fun

    def is_match(self, data: Any) -> bool:
        """This checks whether 'data' matches something we expect."""
        return self._match_fun(data)

    async def on_match_success(self, data: Any) -> Any:
        """This should be called on the successful match. The handler may
        return a value or an awaitable; an awaitable is awaited."""
        x = self._match_success_fun(data)
        LOG.debug("----3 match handler returned %s", x)
        # Handlers in use return plain values (handle_do_nothing, the
        # gen_server call/info wrappers); awaiting a tuple raised TypeError
        # and killed the receiving process (net_kernel on every ping).
        if inspect.isawaitable(x):
            return await x
        return x


class Match(object):
    """
    Match class to mimic an aid in the erlang pattern matching used in calls
    and, in our case more importantly, in receive
    """

    def __init__(
        self, patterns: Optional[Sequence[Union[Pattern, _PatternSpec]]] = None
    ) -> None:
        if not patterns:
            # make catch all that returns raw data
            patterns = [(None, None)]
        self._patterns: list[Pattern] = [_make_pattern(p) for p in patterns]

    def __call__(self, data: Any) -> Union[Pattern, Literal[False]]:
        for p in self._patterns:
            if p.is_match(data):
                return p
        return False

    def is_match(self, data: Any) -> Union[Pattern, Literal[False]]:
        """The first pattern that matches ``data``, or False."""
        return self(data)
