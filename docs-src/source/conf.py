"""Sphinx configuration of the Pyrlang documentation.

Build (the same command on Windows, in WSL and in CI), with the package
installed and the ``docs`` dependency group::

    python -m sphinx -W --keep-going -b html docs-src/source docs-src/build/html
"""

import os
import tomllib
from datetime import date
from pathlib import Path

# Where the Pyrlang sites are published, one directory per project
# (``/pyrlang/``, ``/term/``, ``/epmd/``). ``PYRLANG_DOCS_BASE_URL`` overrides
# it for a staging host.
DOCS_BASE_URL: str = os.environ.get(
    "PYRLANG_DOCS_BASE_URL", "https://pyrlang.clau.se"
).rstrip("/")

project = "Pyrlang"
author = "Dmytro Lytovchenko, Johan Sommerfeld"
copyright = "2017-%d, Erlang Solutions Ltd., S2HC Sweden AB" % date.today().year
# The version of the sources being documented: an editable install keeps
# the metadata of the version it was installed at.
_PYPROJECT = Path(__file__).resolve().parents[2] / "pyproject.toml"
release = tomllib.loads(_PYPROJECT.read_text(encoding="utf-8"))["project"]["version"]
version = release
language = "en"

extensions = [
    "myst_parser",
    "sphinx.ext.autodoc",
    "sphinx.ext.autosummary",
    "sphinx.ext.doctest",
    "sphinx.ext.intersphinx",
    "sphinx_copybutton",
]
templates_path = ["_templates"]
exclude_patterns: list[str] = []

# Every unresolved cross-reference is a warning, and the build runs with -W.
nitpicky = True
# asyncio classes under the names of the modules that implement them; the
# Python documentation has them as asyncio.Future, asyncio.Queue, ...
nitpick_ignore = [
    ("py:class", "_asyncio.Future"),
    ("py:class", "_asyncio.Task"),
    ("py:class", "asyncio.events.AbstractServer"),
    ("py:class", "asyncio.events.TimerHandle"),
    ("py:class", "asyncio.protocols.Protocol"),
    ("py:class", "asyncio.queues.Queue"),
    ("py:class", "asyncio.transports.Transport"),
]

autosummary_generate = True
# Read by _templates/autosummary/module.rst: modules left out of the
# reference (none).
autosummary_context: dict[str, list[str]] = {"skip_modules": []}
autodoc_member_order = "bysource"
autodoc_typehints = "description"
autodoc_typehints_description_target = "documented"

myst_heading_anchors = 3


def _inventory(project: str, repository: str) -> tuple[str, tuple[str | None, ...]]:
    """Where intersphinx reads the object inventory of a sibling site: a
    local build of the sibling repository when there is one (a directory
    named by ``PYRLANG_DOCS_INVENTORIES`` with ``<project>/objects.inv``, or
    ``../<repository>/docs-src/build/html`` in the development workspace),
    then the published site."""
    candidates = []
    given = os.environ.get("PYRLANG_DOCS_INVENTORIES")
    if given:
        candidates.append(Path(given) / project / "objects.inv")
    workspace = Path(__file__).resolve().parents[3]
    candidates.append(
        workspace / repository / "docs-src" / "build" / "html" / "objects.inv"
    )
    local = [str(path) for path in candidates if path.exists()]
    return "%s/%s/" % (DOCS_BASE_URL, project), (*local[:1], None)


intersphinx_mapping = {
    "python": ("https://docs.python.org/3", None),
    "term": _inventory("term", "term-src"),
    "epmd": _inventory("epmd", "Epmd"),
}

html_theme = "furo"
html_title = "Pyrlang %s" % release
html_baseurl = DOCS_BASE_URL + "/pyrlang/"
# Links to the sibling sites, for use in the pages as {{ term_site }}.
# Whole links: MyST substitutes text, not the URL inside [text](url).
myst_substitutions = {
    "term_site": "[Term](%s/term/)" % DOCS_BASE_URL,
    "epmd_site": "[Epmd](%s/epmd/)" % DOCS_BASE_URL,
    "term_data_types": "[Data types](%s/term/data_types.html)" % DOCS_BASE_URL,
}
myst_enable_extensions = ["substitution"]
