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
"""Notebook calls: a process that keeps the results of calls made from
Erlang (``py.erl``) for use in later calls.
"""

import logging
from typing import Any, Dict, List, Sequence, Tuple, Union

from term.atom import Atom
from term.basetypes import Term
from term.pid import Pid

from pyrlang.gen.decorators import CallDecorator
from pyrlang.gen.decorators import call as main_call
from pyrlang.gen.gen_server import GenServer
from pyrlang.util import as_str

LOG = logging.getLogger("pyrlang.notebook")


def call(name: str, msg_len: int = 2) -> CallDecorator:
    """specific decorator function

    Handle the decorator where we expect a tuple of a specific size and
    the first item being an atom with specific name
    """
    atom = Atom(name)

    def pattern_match(msg: Any) -> bool:
        if type(msg) != tuple:
            return False
        if len(msg) != msg_len:
            return False
        if msg[0] != atom:
            return False
        return True

    return main_call(pattern_match)


class Notebook(GenServer):
    """Implements a flow for performing remote calculations from Erlang on
    Python node, while storing the results on Python side until they are
    ready. Each call result is stored in notebook history and a value index
    is returned to the caller. This index can be used as an argument
    in subsequent calls.
    """

    def __init__(self, options: dict[str, Any]) -> None:
        super().__init__()

        # Values are results of arbitrary Python calls, hence Any.
        self.history_: Dict[Any, Any] = dict()
        """ Recent calculation results indexed by integers or names. """

        self.history_ids_: List[Any] = []
        """ Log of recent value ids in their creation order. Values, which were
            deleted because of history size limit, are also deleted here. """

        self.value_id_ = 1
        """ Next id to be used as result index. """

        self.history_limit_ = options.get("history", 50)
        """ History dict will be trimmed when its length is greater than this 
            limit to save memory. Attempt to refer to a trimmed value will 
            create value_not_found exception, also propagated to Erlang side. 
        """

    @call("nb_call")
    def nb_call(self, msg: Any) -> tuple[Any, ...]:
        """Remote call from ``py.erl``: Calls function defined in ``args``,
        stores the result in history.

        :param msg: contains param in msg[1] ``path``: list of strings
            where first one is to be imported and remaining are used to
            find the function; ``args``: list of arguments for the callable;
            ``kwargs``; ``immediate``: will return the value instead of the
            value ref if this is ``True``, also will not update the history.
        :returns: Index for stored history value.
        """
        param = msg[1]
        call_path = param[Atom("path")]
        call_args = self._resolve_valuerefs_in_args(param[Atom("args")])
        call_kwargs = self._resolve_valuerefs_in_kwargs(param[Atom("kwargs")])
        call_imm = param[Atom("immediate")]

        fn = self._resolve_path(call_path)
        result = fn(*call_args, **call_kwargs)

        if call_imm:
            return Atom("value"), result

        index = self._store_result(result)
        return Atom("ok"), result.__class__.__name__, index

    @call("nb_batch", 3)
    def nb_batch(self, msg: Any) -> tuple[Term, ...]:
        """Take a remote call from Erlang to execute batch of Python calls.

        :return: ``{value, Result}`` of the last call when the batch is run
            with ``immediate``, else ``{ok, TypeName, ValueId}`` of the stored
            result, as :py:meth:`nb_call`
        """
        batch = msg[1]
        param = msg[2]
        if not batch:
            return Atom("error"), Atom("batch_empty"), None

        call_imm = param[Atom("immediate")]
        result: Term = None
        last_result_name: Term = None
        for bitem in batch:
            call_path = bitem[Atom("path")]
            call_args = self._resolve_valuerefs_in_args(bitem[Atom("args")])
            call_kwargs = self._resolve_valuerefs_in_kwargs(bitem[Atom("kwargs")])
            call_ret = bitem[Atom("ret")]

            fn = self._resolve_path(call_path)
            result = fn(*call_args, **call_kwargs) if callable(fn) else None
            last_result_name = self._store_result_as(result, call_ret)

        if call_imm:
            return Atom("value"), result

        return Atom("ok"), result.__class__.__name__, last_result_name

    def _store_result(self, result: Any) -> int:
        """Store result as a new numbered value. Trim overflowing values over
        the ``history_limit_``.
        """
        index = self.value_id_
        self.value_id_ += 1
        self.history_[index] = result
        self.history_ids_.append(index)
        self._maybe_trim_history()
        return index

    def _store_result_as(self, result: Any, store_key: Term) -> Term:
        """Store result as a new named value. Trim overflowing values over
        the ``history_limit_``.
        """
        LOG.debug("Store as %s => %s", store_key, result)
        self.history_[store_key] = result
        self.history_ids_.append(store_key)
        self._maybe_trim_history()
        return store_key

    def _maybe_trim_history(self) -> None:
        if len(self.history_ids_) <= self.history_limit_:
            return

        # Trim the history by deleting extra items in history_ids_
        overflow = len(self.history_ids_) - self.history_limit_
        trim_ids = self.history_ids_[0:overflow]

        for i in trim_ids:
            del self.history_[i]

        del self.history_ids_[0:overflow]

    @call("nb_retrieve")
    def nb_retrieve(self, msg: Any) -> tuple[Atom, Any]:
        """Remote call from ``py.erl``: Retrieves a historical value by index."""
        value_id = msg[1]
        if value_id in self.history_:
            return Atom("ok"), self.history_[value_id]

        return Atom("error"), Atom("not_found")

    # Returns whatever the import and getattr chain yields, hence Any.
    def _resolve_path(self, p: Union[str, List[Any]]) -> Any:
        """Imports p[0] and then follows the list p, by applying getattr()
        repeatedly."""
        if isinstance(p, str):
            p = [p]

        # First element would be the import, or a stored value reference
        first_path_element = p[0]
        if isinstance(first_path_element, tuple) and first_path_element[0] == Atom(
            "$pyrlangval"
        ):
            # First element is {'$pyrlangval', X} - query the value
            val = self._retrieve_value(first_path_element)
        else:
            # First element is a string, import it
            val = __import__(as_str(first_path_element))

        # Follow the elements in path, and getattr deeper
        for item in p[1:]:
            val = getattr(val, as_str(item))

        return val

    def _retrieve_value(self, pyrlang_val: Sequence[Term]) -> Any:
        k = pyrlang_val[1]

        if k not in self.history_:
            LOG.error(
                "Value id %s not found in history (keys %s)", k, self.history_.keys()
            )

        return self.history_[k]

    def _resolve_valuerefs_in_args(self, args: list[Any]) -> list[Any]:
        """For list of args, find pyrlangval references and resolve them from
        the history dict.
        """

        def resolve_arg(pyrlangval_tuple: Any) -> Any:
            if isinstance(pyrlangval_tuple, tuple) and pyrlangval_tuple[0] == Atom(
                "$pyrlangval"
            ):
                return self._retrieve_value(pyrlangval_tuple)

            return pyrlangval_tuple

        return list(map(resolve_arg, args))

    def _resolve_valuerefs_in_kwargs(self, dct: dict[Any, Any]) -> dict[Any, Any]:
        """For a dict of args, find pyrlangval references in dict values and
        resolve them from the history dict.
        """

        def resolve_arg(key_val: tuple[Any, Any]) -> tuple[Any, Any]:
            key, pyrlangval_tuple = key_val
            if isinstance(pyrlangval_tuple, tuple) and pyrlangval_tuple[0] == Atom(
                "$pyrlangval"
            ):
                return key, self._retrieve_value(pyrlangval_tuple)

            return key, pyrlangval_tuple

        return dict(map(resolve_arg, dct.items()))

    @call("exit")
    def handle_exit_call(self, msg: Any) -> Atom:
        """Remote call from ``py.erl``: end the notebook."""
        reason = msg[1]
        self.exit(reason)
        return Atom("ok")


def new_context(options: dict[str, Any]) -> Pid:
    """Create a new remote-call notebook context. Node_name argument will be
    automatically prepended to args by Rex.
    """
    nb = Notebook(options=options)
    return nb.pid_
