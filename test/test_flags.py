"""The distribution flag table equals OTP's ``dist.hrl`` (plan step PYRL-02)."""

import re
from pathlib import Path

import pytest

from pyrlang.dist_proto import flags

# OTP's header, from the sparse checkout in the workspace root.
DIST_HRL = (
    Path(__file__).resolve().parents[2]
    / "reference"
    / "otp"
    / "lib"
    / "kernel"
    / "include"
    / "dist.hrl"
)

# `-define(NAME, <body>).` with the body possibly spanning lines.
_DEFINE = re.compile(r"^-define\((\w+),\s*(.*?)\)\.", re.MULTILINE | re.DOTALL)


def _header_values() -> dict[str, int]:
    """Every DFLAG define of the header, evaluated."""
    values: dict[str, int] = {}
    for name, body in _DEFINE.findall(DIST_HRL.read_text(encoding="utf-8")):
        if "DFLAG" not in name:
            continue
        expr = re.sub(r"16#([0-9a-fA-F]+)", r"0x\1", body)
        expr = expr.replace("bsl", "<<").replace("bor", "|")
        expr = re.sub(r"\?(\w+)", r"\1", expr)
        values[name] = eval(expr, {"__builtins__": {}}, values)
    return values


def test_flags_equal_dist_hrl() -> None:
    if not DIST_HRL.exists():
        pytest.skip("reference/otp is not checked out (plan section 4)")
    header = _header_values()
    assert len(header) > 30
    ours = {name: getattr(flags, name, None) for name in header}
    assert ours == header
