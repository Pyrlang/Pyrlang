# Pyrlang - Erlang node in Python

This is a drop-in Erlang node implementation in Python 3, implementing
a network Erlang node protocol. It was designed to allow interoperation between
existing Python projects and BEAM languages: Erlang, Elixir, Gleam, Luaerl,
LFE, Clojerl and such.

With just a few lines of startup code your Python program becomes an Erlang
network node, participating in the Erlang cluster.

## Features

*   Erlang distribution protocol of Erlang/OTP 25 to 29 (see the tables
    below)
*   Registry of Python 'processes', which have an Erlang-compatible process
    identifier and an optional registered name
*   Send and receive messages locally and remotely by pid, name or alias
*   Can link and monitor Erlang from Python and Python from Erlang
*   `net_adm` pings supported
*   RPC calls to Python (Erlang `rpc:call`, `erpc:call`). Exceptions are
    propagated from Python back to Erlang;
*   `pyrlang.gen.gen_server.GenServer` descendant from `pyrlang.process.Process`
    allows accepting generic calls mapped to Python class members

## Compatibility

<!-- compatibility-start -->
| Erlang/OTP | Status |
| ---------- | ------ |
| 29 | Supported, tested (29.1.2) |
| 28 | Supported, tested (28.4.1) |
| 27 | Supported, tested (27.3.4.19) |
| 26 | Supported, tested (26.2.5.21) |
| 25 | Supported, tested (25.3.2.21) |
| 24 and older | Not supported |

Python 3.11 or newer is required. Every release in the table runs the full
interop test suite against Pyrlang: real Erlang nodes talking to Pyrlang
over the network, including mixed clusters of an old and a new release.
Pyrlang depends on [Term](https://github.com/Pyrlang/Term) (`pyrlang-term`)
for the External Term Format; its native (Rust) codec is used when
installed, otherwise its pure-Python one.

### Distribution features

"Since" is the Erlang/OTP release that introduced the feature.

| Feature | Since | Pyrlang |
| ------- | ----- | ------- |
| Handshake version 6 (`'N'` messages, 64-bit flags, 32-bit creation) | 23 | Yes, the only version spoken |
| Flags mandatory in OTP 25 and 26 (`DFLAG_V4_NC`, `DFLAG_UNLINK_ID`, ...) | 25/26 | Yes |
| Messages by pid or registered name (`SEND`, `REG_SEND`, `SEND_SENDER`) | — / 21 | Yes |
| Links, link protocol with `UNLINK_ID` / `UNLINK_ID_ACK` | 23.3 | Yes |
| Monitors (`MONITOR_P`, `DEMONITOR_P`, `MONITOR_P_EXIT`) | — | Yes |
| Exit signals with the reason as payload (`DFLAG_EXIT_PAYLOAD`) | 22 | Yes |
| Distribution header, atom cache, fragmented messages | 22 | Yes; received atom cache entries are used, none are sent |
| Process aliases (`ALIAS_SEND`) | 24 | Yes |
| Alternate action signals (`ALTACT_SIG_SEND`) | 28 | Yes; message priority is not kept |
| Spawn requests: `rpc:call`, `erpc`, `spawn(Node, M, F, A)` into Python | 23 | Yes (`Node.register_spawnable`); Python cannot spawn on Erlang nodes |
| Native records (`RECORD_EXT`) | 29 | Yes |
| Dynamic node names (`-name undefined`) | 23 | As the connecting node only |
| Distribution without EPMD | 23 | Yes (`Node(epmd=False)`, `Node.connect`) |
| Net ticks (`net_ticktime`) | — | Yes |
| Trace tokens (`*_TT` messages) | — | Accepted; the token is dropped |
| `trap_exit` | — | No |
| Flow control (a slow receiver holds back the sender, both ways) | — | Yes (`dist_buf_busy_limit`, `recv_backlog_*`) |

Every term type that an Erlang/OTP 29 node sends by default can be decoded
and encoded, including V4 pids, ports and references, bitstrings, export
funs and native records.
<!-- compatibility-end -->

Where Pyrlang knowingly behaves differently from an Erlang node,
[KNOWN-DIFFERENCES.md](KNOWN-DIFFERENCES.md) lists it.

## Performance

<!-- performance-start -->
Measured with the load tests in `test/test_stress.py` (run them with
`pytest test -m stress`). Three Erlang nodes (OTP 25.3, 29.1 and 29.1, 4
schedulers each) and two Pyrlang nodes (one inside pytest, one in its own
process) form a full mesh and exchange traffic for 60 s. Every message is
checked on arrival; in the runs below none was lost, duplicated, reordered
or altered, and every call was answered.

Each Pyrlang node runs on one Python thread, which is the limit in every
row: no Erlang scheduler was more than 41% busy. Figures are totals over
both Pyrlang nodes. One message is one Erlang `!` to or from a Pyrlang
node; an echo is two. The columns are Term's native codec as a debug build
(what an editable install of Term builds) and as a release build (what a
wheel or `pip install` from source builds). Latency is p50 / p99.

| Traffic | Debug build | Release build | Release vs debug |
| ------- | ----------- | ------------- | ---------------: |
| Echo: Erlang processes send to a Python process, which sends each message back (8 in flight per sender) | 77 000 msgs/s, 4.9 / 7.1 ms per round trip | 169 000 msgs/s, 2.2 / 3.9 ms | 2.2× |
| Fan-out: Python processes send to Erlang processes | 79 000 msgs/s | 215 000 msgs/s | 2.7× |
| `gen_server:call` into a Python `GenServer`, and calls from Python through Erlang's `rex` | 19 800 calls/s | 33 700 calls/s | 1.7× |
| Relay: Erlang → Python → (Python →) Erlang, acknowledged by the receiver | 27 900 msgs/s, 7.2 / 13.6 ms end to end | 58 700 msgs/s, 3.4 / 6.8 ms | 2.1× |
| Everything at once: all of the above, link/monitor churn, the full payload mix | 11 200 msgs/s, 284 MB/s | 24 900 msgs/s, 632 MB/s | 2.2× |
| The same, the second Pyrlang node on Term's pure-Python codec | 8 400 msgs/s, 218 MB/s | 16 400 msgs/s, 429 MB/s | 2.0× |
| The full payload mix alone, through echo and relays | 5 600 msgs/s, 330 MB/s | 13 400 msgs/s, 795 MB/s | 2.4× |

On average (geometric mean over the rows) a release build moves 2.2× the
traffic of a debug build. The full payload mix has big integers, maps
nested 1000 deep, binaries up to 8 MB and native records; with everything
at once, echo latency is 58 ms at p50 and 441 ms at p99 with the debug
build and 19 ms / 195 ms with the release build, because large messages
queue behind each other.

Setup: Intel Core i9-14900KF, WSL2 (Ubuntu 25.04) with the WSL virtual
machine limited to the eight performance cores (16 logical processors) and
the tests pinned to them, CPython 3.13.13, the same seed for every run.
Debug figures are the mean of two runs, which differed by at most 6%;
release figures are one run. Treat the numbers as orders of magnitude for
your own sizing, not as a benchmark.

### Term codec

Pyrlang encodes and decodes messages with
[Term](https://github.com/Pyrlang/Term), which has a Python codec and a
native codec written in Rust. Term's benchmark runs both, and Erlang/OTP's
own `binary_to_term/1` and `term_to_binary/1`, over 14 workloads (control
tuples, `gen_server` calls, lists, maps, binaries, pids, big integers, the
test corpora). The table is the time of one call averaged over all
workloads:

| Operation | Python codec | Rust codec | OTP | Rust vs Python | OTP vs Rust |
| --------- | -----------: | ---------: | --: | -------------: | ----------: |
| Decode    | 7 766 µs | 398 µs | 252 µs | 19.5× faster | 1.6× faster |
| Encode    | 4 605 µs | 253 µs | 133 µs | 18.2× faster | 1.9× faster |
| Both      | 6 186 µs | 326 µs | 192 µs | 19.0× faster | 1.7× faster |

A plain average is led by the largest workloads. Taken per workload
(geometric mean), the Rust codec is 9.9× faster than the Python codec and
OTP is 1.8× faster than the Rust codec; for small messages such as a
control tuple or a `gen_server` call OTP is 3.3 to 3.7× faster, and on no
workload more than 10×. OTP builds terms on a process heap, the codecs
build Python objects, so this shows the distance to OTP rather than a
like-for-like comparison.

Setup: the same machine, one pinned core, CPython 3.13.13, Erlang/OTP
29.1.2, a release build of the native codec. Term's README has the table
per workload and the command to run it.
<!-- performance-end -->

## Documentation

https://pyrlang.clau.se/pyrlang/ has the guide with runnable examples, the
API reference and the list of known differences from an Erlang node. The
sources are in `docs-src/`; `make docs` builds them (Sphinx).

## Installing

```
pip install pyrlang
```

From source, with [Term](https://github.com/Pyrlang/Term) cloned next to
this repository:

```
pip install -e ../Term --config-settings editable_mode=compat
pip install --no-deps -e .
```

## A first example

`examples/e02_registered_process.py` starts a node with a process that
answers messages:

```
python examples/e02_registered_process.py
```

```erlang
$ erl -name erl@127.0.0.1 -setcookie COOKIE
(erl@127.0.0.1)1> {my_process, 'py@127.0.0.1'} ! {self(), <<"hi">>}.
(erl@127.0.0.1)2> flush().
Shell got {echo,<<"hi">>}
```

## Support & Questions

For those times when you absolutely need assistance and email is too slow, here's a Discord channel: https://discord.gg/pWWe7Wx and there is a Slack channel `#pyrlang` on https://erlanger.slack.com/

