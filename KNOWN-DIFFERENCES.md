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
- **`DFLAG_V4_NC` is not sent yet.** It and `DFLAG_MANDATORY_25_DIGEST`
  are missing from the flags Pyrlang advertises, so OTP 26–29 answer
  `not_allowed` ("cannot handle ["V4_NC"]"); only OTP 25 connects. Fixed by
  plan step PYRL-08.

## Links and exit signals

- **No `trap_exit`.** A Python process with an active link always exits
  with the reason of the exit signal (any reason but `normal`). Example: an
  Erlang process linked to a `Process` does `exit(boom)` → the `Process`
  exits with `boom`; it cannot receive `{'EXIT', Pid, boom}` instead.
- **Monitors are not told about a lost connection.** OTP delivers `DOWN`
  with reason `noconnection` for monitors over a connection that goes
  down; Pyrlang does this for links only.
- **The obsolete `UNLINK` signal (4) is ignored,** as the protocol says
  for a node that advertises `DFLAG_UNLINK_ID`. OTP 25 (not 26+) would
  still act on it. Example: `{4, From, To}` → logged, the link stays.
