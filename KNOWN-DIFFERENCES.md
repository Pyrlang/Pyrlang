# Known differences

Where Pyrlang knowingly behaves differently from an Erlang/OTP 29 node. One
bullet each: what, an example, why. Remove a bullet when the difference is
gone.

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
- **Mandatory flags are not sent yet.** `DFLAG_V4_NC`, `DFLAG_UNLINK_ID`
  and `DFLAG_MANDATORY_25_DIGEST` are missing from the flags Pyrlang
  advertises, so OTP 26–29 answer `not_allowed` ("cannot handle ["V4_NC",
  "UNLINK_ID"]"); only OTP 25 connects. Fixed by plan step PYRL-08.
