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
"""Exceptions of the ``pyrlang`` package."""

import logging
from typing import Any

LOG = logging.getLogger("pyrlang")


class PyrlangException(Exception):
    """Base class of every exception Pyrlang raises."""

    pass


class NodeException(PyrlangException):
    """The node cannot do what was asked: it was destroyed, has no name yet,
    or the other node is not known."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("NodeException: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)


class ProcessNotFoundError(NodeException):
    """There is no process with that pid or name."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("NoProcess: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)


class BadArgError(PyrlangException):
    """An argument has a value that cannot be used."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("Bad Argument: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)


class EPMDClientError(PyrlangException):
    """EPMD answered with an error or with something that is no answer."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("EPMD: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)


class EPMDConnectionError(PyrlangException):
    """EPMD cannot be reached, or does not answer in time."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("EPMD: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)


class DistributionError(PyrlangException):
    """The distribution protocol failed: a handshake that did not succeed, or
    malformed data from a peer."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("DistributionError: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)


class ConnectionNotAllowedError(DistributionError):
    """The peer answered the handshake with status not_allowed: it lacks a
    mandatory flag from us, or its allow-list excludes this node.
    """


class SimultaneousConnectError(DistributionError):
    """Both nodes connected to each other at once and this node's attempt lost
    (status nok, or our acceptor preferred the peer's connection).
    """


class ProcessTimeoutError(PyrlangException):
    """``Process.receive`` got no matching message in time."""

    def __init__(self, msg: object, *args: Any, **kwargs: Any) -> None:
        LOG.error("ProcessTimeoutError: %s", msg)
        Exception.__init__(self, msg, *args, **kwargs)
