# Convenience targets. The examples are described in docs-src/source/guide.md.

PY ?= python3
# Set ERLBIN to use some custom erlang version
ERLBIN ?=
ERL = $(ERLBIN)erl -name erl@127.0.0.1 -setcookie COOKIE

# An Erlang shell to try the examples from.
.PHONY: erlshell
erlshell:
	$(ERL)

# A Python node, py@127.0.0.1, with the process `my_process`.
.PHONY: pynode
pynode:
	$(PY) examples/e02_registered_process.py

# The notebook examples; they need `make pynode` running in another terminal.
.PHONY: notebook
notebook:
	erlc -o examples py.erl/py.erl examples/e06_notebook_calls.erl examples/e07_notebook_batch.erl
	$(ERL) -noshell -pa examples -s e06_notebook_calls
	$(ERL) -noshell -pa examples -s e07_notebook_batch

.PHONY: docs
docs:
	$(PY) -m sphinx -W --keep-going -b html docs-src/source docs-src/build/html

# Publish docs-src/build/html (docs-src/DEPLOY.md).
.PHONY: docs-deploy
docs-deploy:
	tools/deploy-docs.sh

# Tests that need no Erlang; see AGENTS.md for the interop matrix.
.PHONY: test
test:
	$(PY) -m pytest test -m "not erlang"
