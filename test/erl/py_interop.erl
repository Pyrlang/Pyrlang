%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 1997-2025. All Rights Reserved.
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%% %CopyrightEnd%
%%

%% Erlang side of the Pyrlang interop tests (plan step PYRL-08).
%%
%% The term generators are copied from OTP's
%% erts/emulator/test/distribution_SUITE.erl (maint-29); each says which
%% test case it is from. echo/3 and the atom/pid/port/ref builders are
%% Pyrlang's own, shorter than the suite's helpers.

-module(py_interop).

-export([echo/3, atom_data/0, unicode_atom_data/0, verify_atom_data/1]).

%% Send Term to the process registered as Name on Node, which answers
%% {echo, TermAsItSawIt}.
echo(Node, Name, Term) ->
    {Name, Node} ! {self(), Term},
    receive
        {echo, Reply} -> Reply
    after 20000 ->
        timeout
    end.

%% From distribution_SUITE:atom_roundtrip
atom_data() ->
    lists:map(fun (N) ->
                      ATxt = "a"++integer_to_list(N),
                      {list_to_atom(ATxt), ATxt}
              end,
              lists:seq(1, 2000)).

%% From distribution_SUITE:atom_roundtrip
verify_atom_data(AtomData) ->
    lists:foreach(fun ({Atom, AtomTxt}) when is_atom(Atom) ->
                          AtomTxt = atom_to_list(Atom);
                      ({PPR, AtomTxt}) ->
                          % Pid, Port, or Ref
                          AtomTxt = atom_to_list(node(PPR))
                  end,
                  AtomData).

%% From distribution_SUITE:unicode_atom_roundtrip
unicode_atom_data() ->
    [uc_pid_tup(lists:seq(16#1f600, 16#1f600+249) ++ "@host"),
     uc_pid_tup(lists:seq(16#1f600, 16#1f600+30) ++ "@host"),
     uc_port_tup(lists:seq(16#1f600, 16#1f600+249) ++ "@host"),
     uc_port_tup(lists:seq(16#1f600, 16#1f600+30) ++ "@host"),
     uc_ref_tup(lists:seq(16#1f600, 16#1f600+249) ++ "@host"),
     uc_ref_tup(lists:seq(16#1f600, 16#1f600+30) ++ "@host"),
     uc_atom_tup(lists:seq(16#1f600, 16#1f600+254)),
     uc_atom_tup(lists:seq(16#1f600, 16#1f600+63)),
     uc_atom_tup(lists:seq(0, 254)),
     uc_atom_tup(lists:seq(100, 163)),
     uc_atom_tup(lists:seq(200, 354)),
     uc_atom_tup(lists:seq(200, 263)),
     uc_atom_tup(lists:seq(2000, 2254)),
     uc_atom_tup(lists:seq(2000, 2063)),
     uc_atom_tup(lists:seq(65500, 65754)),
     uc_atom_tup(lists:seq(65500, 65563))
     | lists:map(fun (N) ->
                         uc_atom_tup(lists:seq(64000+N, 64254+N))
                 end, lists:seq(1, 2000))].

uc_atom_tup(ATxt) ->
    Atom = binary_to_atom(unicode:characters_to_binary(ATxt), utf8),
    ATxt = atom_to_list(Atom),
    {Atom, ATxt}.

%% ATOM_UTF8_EXT of a node name, for the hand-built terms below.
node_ext(ATxt) ->
    Bin = unicode:characters_to_binary(ATxt),
    <<118, (byte_size(Bin)):16, Bin/binary>>.

%% PID_EXT
uc_pid_tup(ATxt) ->
    Pid = binary_to_term(<<131, 103, (node_ext(ATxt))/binary, 4711:32, 17:32, 1>>),
    true = is_pid(Pid),
    ATxt = atom_to_list(node(Pid)),
    {Pid, ATxt}.

%% PORT_EXT
uc_port_tup(ATxt) ->
    Port = binary_to_term(<<131, 102, (node_ext(ATxt))/binary, 4711:32, 2>>),
    true = is_port(Port),
    ATxt = atom_to_list(node(Port)),
    {Port, ATxt}.

%% NEW_REFERENCE_EXT with three id words
uc_ref_tup(ATxt) ->
    Ref = binary_to_term(<<131, 114, 3:16, (node_ext(ATxt))/binary, 3,
                           4711:32, 17:32, 4711:32>>),
    true = is_reference(Ref),
    ATxt = atom_to_list(node(Ref)),
    {Ref, ATxt}.
