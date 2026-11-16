"""Importing the library has no side effects on the application (plan step
PYRL-20)."""

import os
import subprocess
import sys

import pytest

# Imports every module of the package and reports loggers with a level and
# handlers on the root logger.
_PROBE = """
import importlib, logging, pkgutil
import pyrlang
for module in pkgutil.walk_packages(pyrlang.__path__, "pyrlang."):
    importlib.import_module(module.name)
levels = sorted(
    name
    for name, logger in logging.root.manager.loggerDict.items()
    if isinstance(logger, logging.Logger) and logger.level != logging.NOTSET
)
print(levels, logging.root.level == logging.WARNING, logging.root.handlers)
"""


@pytest.mark.parametrize(
    "env",
    [
        pytest.param({}, id="plain"),
        pytest.param(
            {"PYRLANG_LOG_LEVEL": "DEBUG", "PYRLANG_ENABLE_LOG_FORMAT": "1"},
            id="log-variables-set",
        ),
    ],
)
def test_import_leaves_logging_alone(env: dict[str, str]) -> None:
    """After importing every module no logger has a level and the root
    logger has no handler, whatever the environment says."""
    clean = {k: v for k, v in os.environ.items() if not k.startswith("PYRLANG_LOG")}
    clean.pop("PYRLANG_ENABLE_LOG_FORMAT", None)
    out = subprocess.run(
        [sys.executable, "-c", _PROBE],
        capture_output=True,
        text=True,
        timeout=60,
        env={**clean, **env},
    )
    assert out.returncode == 0, out.stderr
    assert out.stdout.strip() == "[] True []", out.stderr
