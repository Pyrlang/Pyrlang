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
from typing import Any, Awaitable, Callable, Literal, Optional, Union

from term.basetypes import Term

LOG = logging.getLogger(__name__)


def _make_pattern(p):
    if isinstance(p, Pattern):
        return p
    return Pattern(*p)


def always_match(_):
    return True


def handle_do_nothing(data):
    return data


MatchFnType = Callable[[Term], bool]
MatchHandlerFnType = Callable[[Term], Awaitable[Any]]


class Pattern(object):
    """
    A pattern is a pair of matcher function, and an async handler function. Matcher will be
    checked with the incoming message, and if it returned True, the async handler will be invoked.
    This is typically done in the process receive handler, but potential uses are not limited to it.
    """

    def __init__(
        self,
        match_fun: Optional[MatchFnType] = None,
        match_success_fun: Optional[MatchHandlerFnType] = None,
    ):
        if not match_fun:
            match_fun = always_match
        elif not callable(match_fun):
            raise AttributeError(f"match fun {match_fun} not callable")

        if not match_success_fun:
            match_success_fun = handle_do_nothing
        elif not callable(match_success_fun):
            raise AttributeError(f"run fun {match_success_fun} not callable")

        self._match_fun = match_fun  # type: MatchFnType
        self._match_success_fun = match_success_fun  # type: MatchHandlerFnType

    def is_match(self, data: Term) -> bool:
        """This checks whether 'data' matches something we expect."""
        return self._match_fun(data)

    async def on_match_success(self, data: Term) -> Any:
        """This should be called on the successful match."""
        x = self._match_success_fun(data)
        LOG.debug(f"----3 match handler returned {x}")
        return await x


class Match(object):
    """
    Match class to mimic an aid in the erlang pattern matching used in calls
    and, in our case more importantly, in receive
    """

    def __init__(self, patterns=None):
        if not patterns:
            # make catch all that returns raw data
            patterns = [(None, None)]
        self._patterns = [_make_pattern(p) for p in patterns]  # type: [Pattern]

    def __call__(self, data) -> Union[Pattern, Literal[False]]:
        for p in self._patterns:
            if p.is_match(data):
                return p
        return False

    def is_match(self, data: Term) -> bool:
        return self(data)
