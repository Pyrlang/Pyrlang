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

%% Erlang side of the fragment and atom cache tests (plan step PYRL-17).
%%
%% Derived from OTP's erts/emulator/test/distribution_SUITE.erl (maint-29);
%% each function says which test case it is from. The Python node runs a
%% process registered as Name that answers {From, Term} with {echo, Term}.

-module(py_fragments).

-export([big_and_small/4, exit_while_sending/4, contended/5]).

%% One process sends a binary of Size bytes while another sends N small
%% messages; every echo must be equal to what was sent. Returns
%% {BigOk, SmallOk}.
big_and_small(Node, Name, Size, N) ->
    Big = binary:copy(<<"0123456789abcdef">>, Size div 16),
    Parent = self(),
    A = spawn_link(fun() ->
                           Parent ! {self(), py_interop:echo(Node, Name, Big) =:= Big}
                   end),
    B = spawn_link(fun() ->
                           Sent = [{small, I} || I <- lists:seq(1, N)],
                           Got = [py_interop:echo(Node, Name, S) || S <- Sent],
                           Parent ! {self(), Got =:= Sent}
                   end),
    {receive {A, RA} -> RA after 120000 -> timeout end,
     receive {B, RB} -> RB after 120000 -> timeout end}.

%% From distribution_SUITE:exit_dist_fragments (exit_suspend): Procs
%% processes each start, Rounds times, a sender of 1 MB messages and kill
%% it shortly after, so that senders die with messages half sent. Returns
%% the exit reasons of the Procs processes (all `normal`).
exit_while_sending(Node, Name, Procs, Rounds) ->
    Payload = [<<0:100000/unit:8>> || _ <- lists:seq(1, 10)],
    Killers = [spawn_monitor(fun() -> killer(Node, Name, Payload, Rounds) end)
               || _ <- lists:seq(1, Procs)],
    [receive {'DOWN', MRef, _, _, Reason} -> Reason end || {_, MRef} <- Killers].

killer(_Node, _Name, _Payload, 0) ->
    ok;
killer(Node, Name, Payload, N) ->
    {Sender, MRef} = spawn_monitor(fun() -> send_forever(Node, Name, Payload) end),
    receive after N rem 7 -> ok end,
    exit(Sender, die),
    receive {'DOWN', MRef, _, _, _} -> ok end,
    killer(Node, Name, Payload, N - 1).

send_forever(Node, Name, Payload) ->
    {Name, Node} ! {self(), Payload},
    send_forever(Node, Name, Payload).

%% From distribution_SUITE:contended_atom_cache_entry: Pairs processes
%% each send Msgs messages {Ref, Atom}, where the atoms of all processes
%% use the same entry of the atom cache, and check every echo. Type is
%% latin1 or unicode. Returns the list of results (all `ok`).
contended(Node, Name, Type, Pairs, Msgs) ->
    erts_debug:set_internal_state(available_internal_state, true),
    Atoms = conflicting_atoms(Type, Pairs, [node(), Node, Name, echo]),
    Parent = self(),
    Pids = [spawn_link(fun() ->
                               Ref = make_ref(),
                               send_ref_atom({Name, Node}, Ref, A, Msgs),
                               Parent ! {self(), receive_ref_atom(Ref, A, Msgs)}
                       end)
            || A <- Atoms],
    [receive {P, Result} -> Result after 120000 -> timeout end || P <- Pids].

%% From distribution_SUITE:send_ref_atom (with our pid for the echo)
send_ref_atom(_To, _Ref, _Atom, 0) ->
    ok;
send_ref_atom(To, Ref, Atom, N) ->
    To ! {self(), {Ref, Atom}},
    send_ref_atom(To, Ref, Atom, N-1).

%% From distribution_SUITE:receive_ref_atom
receive_ref_atom(_Ref, _Atom, 0) ->
    ok;
receive_ref_atom(Ref, Atom, N) ->
    receive
        {echo, {Ref, Value}} when Value =:= Atom ->
            receive_ref_atom(Ref, Atom, N-1);
        {echo, Other} ->
            {unexpected, Other}
    after 60000 ->
            {timeout, N}
    end.

%% N new atoms that share one atom cache index, which none of Avoid uses.
%% From distribution_SUITE:get_cix and get_conflicting_atoms.
conflicting_atoms(Type, N, Avoid) ->
    Unwanted = [cix(A) || A <- Avoid],
    First = new_atom(Type),
    case lists:member(cix(First), Unwanted) of
        true -> conflicting_atoms(Type, N, Avoid);
        false -> [First | get_conflicting_atoms(Type, cix(First), N - 1)]
    end.

get_conflicting_atoms(_Type, _CIX, 0) ->
    [];
get_conflicting_atoms(Type, CIX, N) ->
    Atom = new_atom(Type),
    case cix(Atom) of
        CIX -> [Atom | get_conflicting_atoms(Type, CIX, N-1)];
        _ -> get_conflicting_atoms(Type, CIX, N)
    end.

cix(Atom) ->
    erts_debug:get_internal_state({atom_out_cache_index, Atom}).

new_atom(latin1) ->
    list_to_atom("atom" ++ integer_to_list(erlang:unique_integer([positive])));
new_atom(unicode) ->
    Text = [16#1f608] ++ "atom" ++ integer_to_list(erlang:unique_integer([positive])),
    binary_to_atom(unicode:characters_to_binary(Text), utf8).
