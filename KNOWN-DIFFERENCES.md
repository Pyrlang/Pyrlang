# Known differences

Where Pyrlang knowingly behaves differently from an Erlang/OTP 29 node. One
bullet each: what, an example, why. Remove a bullet when the difference is
gone.

## Node

- **The creation is chosen by the node, not by EPMD.** An OTP node uses the
  creation from EPMD's `ALIVE2_X_RESP`. Pyrlang picks a random one in
  4..2^32-1 when the `Node` is created and ignores EPMD's, as erl_interface
  nodes do. Why: `Rex`, `NetKernel` and user processes get their pids
  before EPMD has answered. Example: EPMD offers 1794707079, the node's pids
  carry another value; both are non-zero and differ per start.

## Handshake

- **The old `'n'` name message is refused.** OTP 29's `dist_util:recv_name`
  still accepts it (with the `'c'` complement) for OTP 23/24 peers that do
  not use EPMD. Example: `<<"n", 5:16, Flags:32, "a@b">>` → the connection
  is closed. Why: supported peers are OTP 25–29, which always send `'N'`.
- **A peer registered in EPMD with highest version 5 is not contacted.**
  Example: `Node.send` to such a node raises `EPMDConnectionError` ("only
  version 6 ..."), without opening a connection. What OTP 29 does with such
  an EPMD answer was not probed.
- **Node names are not checked when a node is created.** OTP refuses to
  start with a name whose part before `@` is outside `[0-9A-Za-z_-]`
  (`erl -name pyé@127.0.0.1` → "Invalid node name!"); `Node("pyé@127.0.0.1",
  ...)` starts, registers in EPMD as UTF-8 and sends the name as Latin-1 in
  the handshake, like OTP would. A name outside Latin-1 fails only when the
  first handshake is attempted (`DistributionError`).
- **A peer must have OTP 26's mandatory flags, whatever its release.**
  Example: a name message with `MANDATORY_DFLAGS_25` only → `not_allowed`.
  OTP 25 would accept that peer; OTP 26-29 answer as we do. Real OTP 25
  nodes send `DFLAG_V4_NC` and `DFLAG_UNLINK_ID`, so they connect.
- **No allow-list.** `net_kernel:allow/1` has no counterpart: `not_allowed`
  is sent only for missing flags, never for a node name.
- **Status `alive` is always answered `true`.** OTP answers `false` when its
  own setup for that node is no longer the pending one. Pyrlang only
  connects to a node it has no connection to, so the peer's old connection
  is dead from our side.
- **Two unfinished incoming handshakes from one node name both go on;** the
  one that finishes last replaces the other. OTP keeps one of them (`nok`
  or the older one is killed) as soon as the second name message arrives.
- **Connection setup time is fixed and covers outgoing handshakes only.**
  7 s, the default of OTP's `net_setuptime`, not configurable; an incoming
  connection that stops talking during the handshake is not timed out.
  Example: a peer that sends its name and then nothing keeps its socket.
- **Simultaneous connect compares node names as Python strings,** OTP as
  atoms. Same order for ASCII names (all OTP can create); unverified
  beyond that.
- **Not every optional flag is advertised.**
  Besides them `DEFAULT_DFLAGS` has `DFLAG_SEND_SENDER` and
  `DFLAG_EXIT_PAYLOAD`, `DFLAG_ALIAS` and `DFLAG_ALTACT_SIG`, but no
  `DFLAG_SPAWN`, `DFLAG_FRAGMENTS`, `DFLAG_DIST_HDR_ATOM_CACHE` or
  `DFLAG_NATIVE_RECORDS`; each comes with the plan step that implements it
  (PYRL-15 to PYRL-17).

## Connected nodes

- **Trace tokens stop at Pyrlang.** The `_TT` forms of send and exit are
  handled like their plain forms and the token is dropped: nothing a
  Python process sends in response carries it, and no trace events are
  produced. Example: a process with a `seq_trace` token sends to a Python
  process → the message arrives, the reply is untraced.
- **`GROUP_LEADER` (7) is ignored** (logged). Python processes have no
  group leader.
- **Only passive processes can learn a message's sender.**
  `Process.handle_message_from(sender, msg)` gets the pid from `REG_SEND`
  and `SEND_SENDER`; a process that reads its inbox with `receive` gets
  messages only. Erlang processes cannot see the sender at all.
- **A malformed packet always closes the connection at once.** OTP notices
  some bad messages only when the receiving process looks at them
  (`bad_dist_ext_size`); Pyrlang decodes every packet on arrival. Example:
  a `REG_SEND` whose message is cut → the connection is closed, linked
  processes get `noconnection`.

- **Tick intensity is fixed at 4 and the tick time is set per node only.**
  OTP has `net_tickintensity` (4..1000) and can change the tick time of a
  running node (`net_kernel:set_net_ticktime/1,2`); Pyrlang takes
  `Node(net_ticktime=...)` once. A peer is given up after 1.0–1.25 tick
  times of silence, as in OTP with intensity 4.

- **Priority is not kept.** A priority message (`erlang:send(Dest, Msg,
  [priority])`, OTP 28) or priority exit signal is taken like an ordinary
  one: Python processes have no priority aliases and no way to overtake
  queued messages. Example: three priority messages to a pid, a name and
  an alias arrive in the order sent, behind whatever was sent before.
- **An exit signal to an alias or a name is acted on.** `ALTACT_SIG_SEND`
  with the exit flag ends the process behind `To` whether `To` is a pid,
  an active alias or a registered name, with any priority.

## Aliases

- **An alias has no options.** `Process.alias()` is `alias([explicit_unalias])`:
  it stays active until `unalias` or the exit of the process. There is no
  `reply` alias (removed by the first message) and no alias made by
  `monitor/3` or `spawn_request`.
- **A message to an alias on another node needs a sender.**
  `Node.send(None, AliasOfErlangProcess, Msg)` raises `BadArgError`: the
  control messages carry the sender's pid. Erlang always has one.
- **An alias is any reference of the node.** Erlang tells alias references
  from others by their layout; `Process.alias()` returns an ordinary
  3-word reference. Example: `PyAlias ! Msg` on OTP 25–29 is sent to
  Pyrlang as an alias message all the same, and a message to any other
  reference of the node is dropped like one to a removed alias.

## Remote calls

- **`rpc:call/4,5` and `erpc` answer `{badrpc,notsup}`.** Since OTP 23 they
  spawn `erpc:execute_call/4` on the target with a spawn request
  (`DFLAG_SPAWN`), which Pyrlang does not have (plan step PYRL-15). What
  works: `rpc:block_call(Py, math, gcd, [12, 18])` → `6`, and
  `gen_server:call({rex, Py}, {call, M, F, A, group_leader()})`. `py.erl`
  starts its notebook with `rpc:call`, so it is affected.
- **`rex` reports no features.** OTP's `rex` answers `features_request`
  with `[erpc]`; Pyrlang's with `[]` (it answered `[erpc]` without having
  it).
- **Module and function are Python names.** `rpc:block_call(Py, 'os.path',
  basename, [<<"/a/b">>])` imports `os.path` and calls `basename`. An
  exception comes back as `{<<"TypeError">>, #{...}}`, not as `{badrpc, _}`.

## Links and exit signals

- **No `trap_exit`.** A Python process with an active link always exits
  with the reason of the exit signal (any reason but `normal`). Example: an
  Erlang process linked to a `Process` does `exit(boom)` → the `Process`
  exits with `boom`; it cannot receive `{'EXIT', Pid, boom}` instead.
- **A monitor is answered with `MONITOR_P_EXIT` only towards other nodes;**
  a Python process that monitors gets the `DOWN` tuple as a message, there
  being no monitor signal inside Pyrlang.
- **Monitors are not told about a lost connection.** OTP delivers `DOWN`
  with reason `noconnection` for monitors over a connection that goes
  down; Pyrlang does this for links only.
- **The obsolete `UNLINK` signal (4) is ignored,** as the protocol says
  for a node that advertises `DFLAG_UNLINK_ID`. OTP 25 (not 26+) would
  still act on it. Example: `{4, From, To}` → logged, the link stays.
