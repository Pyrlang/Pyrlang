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
"""The ``net_kernel`` process, which answers ``net_adm:ping``."""

import logging

from term.atom import Atom
from term.basetypes import Term

from pyrlang.gen.decorators import call
from pyrlang.gen.gen_server import GenServer

LOG = logging.getLogger(__name__)


class NetKernel(GenServer):
    """A special process which registers itself as ``net_kernel`` and handles
    one specific ``is_auth`` message, which is used by ``net_adm:ping``.
    """

    def __init__(self) -> None:
        """:param node: pyrlang.node.Node"""
        super().__init__()
        self.node_db.get().register_name(self, Atom("net_kernel"))

    @call(
        lambda msg: type(msg) == tuple and len(msg) == 2 and msg[0] == Atom("is_auth")
    )
    def is_auth(self, msg: Term) -> Atom:
        """Answer ``{is_auth, Node}``, the call behind ``net_adm:ping``."""
        return Atom("yes")


__all__ = ["NetKernel"]
