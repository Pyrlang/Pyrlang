%% Copyright 2026, the Pyrlang authors
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%% http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

%% Load driver of the stress tests (plan step PYRL-22).
%%
%% One copy runs on each BEAM node of a test, compiled with that node's
%% erlc. pytest drives it through py_eval, in four calls:
%%
%%   stress_driver:setup(Config)   -> ok    start sinks, receivers, anchors
%%   stress_driver:go()            -> ok    start the traffic
%%   stress_driver:wait_done(Ms)   -> ok    all workers of this node ended
%%   stress_driver:collect(Ms, Path) -> ok  checks; summary to Path (ETF)
%%
%% Config is a map: seed, scale, seconds, patterns (fan_in, fan_out, relay,
%% calls, signals), payloads (small | full), beams ([{Node, OtpRelease}],
%% this node included) and pys (the two Pyrlang nodes).
%%
%% Every message of a stream is {Tag, Seq, Payload}; the receiving end
%% checks order per Tag and the payload. The Pyrlang nodes run the
%% processes of test/stress/stress_procs.py.

-module(stress_driver).

-export([setup/1, go/0, wait_done/1, collect/2, verify/2]).

-define(COORD, stress_driver).
%% Messages in flight per echo or relay stream.
-define(WINDOW, 8).
%% Milliseconds to wait for an echo, an ack, a call reply or a 'DOWN'.
-define(REPLY_TIMEOUT, 30000).
%% Latency samples kept per worker.
-define(LAT_SAMPLES, 5000).
%% Errors kept per pattern, for the failure message.
-define(MAX_ERRORS, 20).
%% Node name of the foreign pids, ports and refs in payloads.
-define(GHOST, 'ghost@nohost').

%% digest/1: a hash of a payload that another node computes the same way,
%% so a receiver can tell whether the payload was altered on its way.
%% erlang:phash2/1 does that, except for native records: OTP 29.1.2 gives
%% the same record a different hash in each VM instance. Records appear
%% only as the whole payload (record_payload/1), so they are hashed by
%% their fields.
-if(?OTP_RELEASE >= 29).
%% A native record (OTP 29) for the payload mix.
-record #stress_rec{a = 1, b = [], c}.
record_payload(X) -> #stress_rec{c = X}.
digest(#stress_rec{a = A, b = B, c = C}) -> erlang:phash2({stress_rec, A, B, C});
digest(P) -> erlang:phash2(P).
-else.
record_payload(X) -> {no_records, X}.
digest(P) -> erlang:phash2(P).
-endif.

%% What every worker needs to know.
-record(ctx, {
    cfg :: map(),
    me :: node(),
    release :: integer(),
    releases :: #{node() => integer()},
    deadline = 0 :: integer(),
    mode :: small | full,
    scale :: pos_integer(),
    pys :: [node()],
    infos = #{} :: #{node() => map()},
    sinks = #{} :: #{node() => [{atom(), pid(), reference()}]},
    anchors = [] :: [pid()]
}).

%%
%% API (called by pytest through py_eval)
%%

setup(Cfg) ->
    Caller = self(),
    {Pid, M} = spawn_monitor(fun() -> coord_init(Cfg, Caller) end),
    Result = receive
                 {Pid, ready} -> ok;
                 {Pid, failed, Why} -> {error, Why};
                 {'DOWN', M, process, Pid, Why} -> {error, {crashed, Why}}
             after 60000 -> {error, setup_timeout}
             end,
    demonitor(M, [flush]),
    Result.

go() ->
    ?COORD ! go,
    ok.

wait_done(Timeout) ->
    call_coord(wait_done, Timeout).

collect(Timeout, Path) ->
    call_coord({collect, Timeout, Path}, Timeout + 10000).

%% rex target of the Python callers: was Payload altered on the way?
verify(Hash, Payload) ->
    case digest(Payload) of
        Hash -> ok;
        _ -> altered
    end.

call_coord(Request, Timeout) ->
    Ref = make_ref(),
    ?COORD ! {Request, self(), Ref},
    receive
        {Ref, Reply} -> Reply
    after Timeout -> {error, timeout}
    end.

%%
%% Coordinator: sets up, starts the workers, gathers their results
%%

coord_init(Cfg, Caller) ->
    register(?COORD, self()),
    ok = net_kernel:monitor_nodes(true),
    erlang:system_flag(scheduler_wall_time, true),
    Beams = maps:get(beams, Cfg),
    Me = node(),
    Ctx0 = #ctx{cfg = Cfg,
                me = Me,
                release = list_to_integer(erlang:system_info(otp_release)),
                releases = maps:from_list(Beams),
                mode = maps:get(payloads, Cfg),
                scale = maps:get(scale, Cfg),
                pys = maps:get(pys, Cfg)},
    Sinks = [start_sink(J) || J <- lists:seq(1, schedulers())],
    Anchors = [spawn(fun anchor/0) || _ <- lists:seq(1, 4)],
    Receivers = [start_receiver() || _ <- lists:seq(1, schedulers() * Ctx0#ctx.scale)],
    case py_infos(Ctx0#ctx.pys) of
        {ok, Infos} ->
            Caller ! {self(), ready},
            Ctx = Ctx0#ctx{infos = Infos, anchors = Anchors},
            coord_ready(Ctx, Sinks, Receivers);
        {error, Why} ->
            Caller ! {self(), failed, Why}
    end.

schedulers() ->
    erlang:system_info(schedulers_online).

%% What each Pyrlang node runs: echo, relay, gen server, churn targets.
py_infos(Pys) ->
    [{stress_ctl, Py} ! {info, self()} || Py <- Pys],
    py_infos(Pys, #{}).

py_infos([], Acc) ->
    {ok, Acc};
py_infos([Py | Rest], Acc) ->
    receive
        {stress_info, Py, Info} -> py_infos(Rest, Acc#{Py => Info})
    after 20000 -> {error, {no_stress_info, Py}}
    end.

coord_ready(Ctx, Sinks, Receivers) ->
    receive
        go ->
            T0 = erlang:statistics(scheduler_wall_time),
            Start = now_ms(),
            Seconds = maps:get(seconds, Ctx#ctx.cfg),
            Ctx1 = Ctx#ctx{deadline = Start + Seconds * 1000,
                           sinks = remote_sinks(Ctx)},
            Workers = start_workers(Ctx1, Receivers),
            St = #{workers => Workers,
                   results => [],
                   py_reports => [],
                   py_expected => py_reports_expected(Ctx1),
                   nodedown => [],
                   start => Start,
                   deadline => Ctx1#ctx.deadline,
                   sched0 => T0},
            coord_run(Ctx1, Sinks, Receivers, St)
    end.

%% Sinks of the other BEAM nodes: {Name, Pid, Alias} each.
remote_sinks(Ctx) ->
    Others = [N || N <- maps:keys(Ctx#ctx.releases), N =/= Ctx#ctx.me],
    maps:from_list([{N, sinks_of(N)} || N <- Others]).

sinks_of(Node) ->
    N = erpc:call(Node, erlang, system_info, [schedulers_online], 20000),
    Names = [sink_name(J) || J <- lists:seq(1, N)],
    [begin
         {Name, Node} ! {get_alias, self()},
         receive {sink_alias, Name, Pid, Alias} -> {Name, Pid, Alias}
         after 20000 -> exit({no_sink, Name, Node})
         end
     end || Name <- Names].

coord_run(Ctx, Sinks, Receivers, St) ->
    #{workers := Workers} = St,
    receive
        {'DOWN', _, process, Pid, Why} when is_map_key(Pid, Workers) ->
            Result = case Why of
                         {result, R} -> R;
                         _ -> #{kind => crashed, pattern => maps:get(Pid, Workers), why => Why}
                     end,
            coord_run(Ctx, Sinks, Receivers,
                      St#{workers := maps:remove(Pid, Workers),
                          results := [Result | maps:get(results, St)]});
        {fan_out_sent, Py, Streams} ->
            Rep = {fan_out, Py, Streams},
            coord_run(Ctx, Sinks, Receivers, St#{py_reports := [Rep | maps:get(py_reports, St)]});
        {rpc_done, Py, Counts} ->
            Rep = {rpc, Py, Counts},
            coord_run(Ctx, Sinks, Receivers, St#{py_reports := [Rep | maps:get(py_reports, St)]});
        {nodedown, Node} ->
            coord_run(Ctx, Sinks, Receivers, St#{nodedown := [Node | maps:get(nodedown, St)]});
        {nodeup, _} ->
            coord_run(Ctx, Sinks, Receivers, St);
        {wait_done, From, Ref} ->
            St1 = wait_workers(St),
            From ! {Ref, ok},
            coord_run(Ctx, Sinks, Receivers, St1);
        {{collect, Timeout, Path}, From, Ref} ->
            St1 = wait_workers(St),
            Summary = summarize(Ctx, Sinks, Receivers, St1, Timeout),
            ok = file:write_file(Path, term_to_binary(Summary)),
            From ! {Ref, ok},
            coord_run(Ctx, Sinks, Receivers, St1)
    end.

%% Wait until every worker ended and every Python report arrived, or, after
%% the traffic's deadline, twice the reply timeout passed without news.
wait_workers(St = #{workers := W, py_reports := Reps, py_expected := Exp})
  when map_size(W) =:= 0, length(Reps) >= Exp ->
    St;
wait_workers(St = #{workers := Workers}) ->
    receive
        {'DOWN', _, process, Pid, Why} when is_map_key(Pid, Workers) ->
            Result = case Why of
                         {result, R} -> R;
                         _ -> #{kind => crashed, pattern => maps:get(Pid, Workers), why => Why}
                     end,
            wait_workers(St#{workers := maps:remove(Pid, Workers),
                             results := [Result | maps:get(results, St)]});
        {fan_out_sent, Py, Streams} ->
            wait_workers(St#{py_reports := [{fan_out, Py, Streams} | maps:get(py_reports, St)]});
        {rpc_done, Py, Counts} ->
            wait_workers(St#{py_reports := [{rpc, Py, Counts} | maps:get(py_reports, St)]});
        {nodedown, Node} ->
            wait_workers(St#{nodedown := [Node | maps:get(nodedown, St)]});
        {nodeup, _} ->
            wait_workers(St)
    after max(0, maps:get(deadline, St) - now_ms()) + ?REPLY_TIMEOUT * 2 ->
        St#{stuck => maps:values(Workers)}
    end.

py_reports_expected(Ctx) ->
    Patterns = patterns(Ctx),
    N = length(Ctx#ctx.pys),
    (case lists:member(fan_out, Patterns) of true -> N; false -> 0 end)
        + (case lists:member(calls, Patterns) of true -> N; false -> 0 end).

patterns(Ctx) ->
    maps:get(patterns, Ctx#ctx.cfg).

%%
%% Starting the workers of each pattern
%%

%% Workers are spawned with a monitor; each exits with {result, Map}.
start_workers(Ctx, Receivers) ->
    Patterns = patterns(Ctx),
    Specs = lists:append([worker_specs(P, Ctx) || P <- Patterns]),
    case lists:member(fan_out, Patterns) of
        true -> command_fan_out(Ctx, Receivers);
        false -> ok
    end,
    case lists:member(calls, Patterns) of
        true -> command_rpc(Ctx);
        false -> ok
    end,
    maps:from_list(
      [begin
           {Pid, _} = spawn_monitor(fun() -> exit({result, Fun()}) end),
           {Pid, Pattern}
       end || {Pattern, Fun} <- Specs]).

seed(Ctx, Parts) ->
    Seed = maps:get(seed, Ctx#ctx.cfg),
    rand:seed_s(exsss, {Seed, erlang:phash2({Ctx#ctx.me, Parts}), 7}).

%% 1. Fan-in: every scheduler sends to the echo of each Pyrlang node, by
%% name, pid or alias.
worker_specs(fan_in, Ctx) ->
    [{fan_in,
      fun() ->
              Info = maps:get(Py, Ctx#ctx.infos),
              Dest = case I rem 3 of
                         0 -> {stress_echo, Py};
                         1 -> maps:get(echo, Info);
                         2 -> maps:get(echo_alias, Info)
                     end,
              Tag = {fan_in, node(), self(), I},
              echo_worker(Ctx, Dest, Tag, seed(Ctx, {fan_in, Py, I}))
      end}
     || Py <- Ctx#ctx.pys, I <- lists:seq(1, schedulers() * Ctx#ctx.scale)];
%% 3. Relay: to the sinks of the other BEAM nodes through one or two
%% Pyrlang relays, the sink named, by pid or by alias.
worker_specs(relay, Ctx) ->
    [P1, P2] = Ctx#ctx.pys,
    Routes = [[{stress_relay, P1}], [{stress_relay, P2}],
              [{stress_relay, P1}, {stress_relay, P2}],
              [{stress_relay, P2}, {stress_relay, P1}]],
    [{relay,
      fun() ->
              Sinks = maps:get(B, Ctx#ctx.sinks),
              {Name, SinkPid, Alias} = lists:nth(1 + (R + I) rem length(Sinks), Sinks),
              Dest = case (R + I) rem 3 of
                         0 -> {Name, B};
                         1 -> SinkPid;
                         2 -> Alias
                     end,
              Recs = Ctx#ctx.release >= 29 andalso maps:get(B, Ctx#ctx.releases) >= 29,
              Tag = {relay, node(), self(), I},
              relay_worker(Ctx, Route, Dest, Tag, Recs, seed(Ctx, {relay, B, R, I}))
      end}
     || B <- maps:keys(Ctx#ctx.sinks),
        {R, Route} <- lists:zip(lists:seq(1, length(Routes)), Routes),
        I <- lists:seq(1, Ctx#ctx.scale)];
%% 4. Calls: gen_server:call to the Python GenServer of each Pyrlang node.
worker_specs(calls, Ctx) ->
    [{calls,
      fun() ->
              Tag = {calls, node(), self(), I},
              call_worker(Ctx, Py, Tag, seed(Ctx, {calls, Py, I}))
      end}
     || Py <- Ctx#ctx.pys, I <- lists:seq(1, schedulers() * Ctx#ctx.scale)];
%% 5. Signal churn: short-lived processes link, monitor, unlink,
%% demonitor and exit, on both sides.
worker_specs(signals, Ctx) ->
    [{signals, fun() -> churn_worker(Ctx, seed(Ctx, {signals, I})) end}
     || I <- lists:seq(1, schedulers() * Ctx#ctx.scale)];
%% 2. Fan-out: the Pyrlang nodes send; started by command_fan_out.
worker_specs(fan_out, _Ctx) ->
    [].

%% 2. Fan-out: each Pyrlang node runs senders towards all receivers of
%% this node; payloads come from a pool made here, with their hashes.
command_fan_out(Ctx, Receivers) ->
    Pool = payload_pool(Ctx, fan_out),
    Ms = remaining_ms(Ctx),
    [{stress_ctl, Py} ! {fan_out, self(), Receivers, Pool, Ms, 2 * Ctx#ctx.scale}
     || Py <- Ctx#ctx.pys],
    ok.

%% 4. Calls the other way: Python callers call rex here (stress_driver:
%% verify/2 judges each payload).
command_rpc(Ctx) ->
    Pool = payload_pool(Ctx, rpc),
    Ms = remaining_ms(Ctx),
    [{stress_ctl, Py} ! {rpc, self(), whereis(rex), Pool, Ms, 2 * Ctx#ctx.scale}
     || Py <- Ctx#ctx.pys],
    ok.

remaining_ms(Ctx) ->
    max(0, Ctx#ctx.deadline - now_ms()).

%% {Hash, Payload} pairs: 255 drawn from the mix, and in the full mix one
%% large binary.
payload_pool(Ctx, Which) ->
    S0 = seed(Ctx, {pool, Which}),
    Recs = Ctx#ctx.release >= 29,
    {Small, _} = lists:foldl(
                   fun(_, {Acc, S}) ->
                           {P, S1} = payload(S, small, Recs),
                           {[{digest(P), P} | Acc], S1}
                   end, {[], S0}, lists:seq(1, 255)),
    Large = case Ctx#ctx.mode of
                full -> [begin B = big_binary(1 bsl 20), {digest(B), B} end];
                small -> []
            end,
    Small ++ Large.

%%
%% Stream tracking: order, gaps, duplicates per Tag
%%

track_new() ->
    #{next => 1, count => 0, skipped => [], gaps => 0, dup => 0,
      reordered => 0, altered => 0, eos => none}.

track(Seq, T = #{next := Next, count := C}) when Seq =:= Next ->
    T#{next := Next + 1, count := C + 1};
track(Seq, T = #{next := Next, count := C, gaps := G, skipped := Sk}) when Seq > Next ->
    Missing = case Seq - Next =< 10000 of
                  true -> lists:seq(Next, Seq - 1);
                  false -> []
              end,
    T#{next := Seq + 1, count := C + 1, gaps := G + (Seq - Next), skipped := Missing ++ Sk};
track(Seq, T = #{count := C, gaps := G, skipped := Sk, dup := D, reordered := R}) ->
    case lists:member(Seq, Sk) of
        true ->
            T#{count := C + 1, gaps := G - 1, reordered := R + 1,
               skipped := lists:delete(Seq, Sk)};
        false ->
            T#{dup := D + 1}
    end.

%% Losses of a finished stream whose last sequence number is Last.
lost(#{next := Next, gaps := G}, Last) ->
    G + max(0, Last - (Next - 1)).

stream_summary(T = #{eos := Eos}) ->
    Last = case Eos of none -> maps:get(next, T) - 1; _ -> Eos end,
    #{count => maps:get(count, T), last => Last, eos => Eos =/= none,
      lost => lost(T, Last), dup => maps:get(dup, T),
      reordered => maps:get(reordered, T), altered => maps:get(altered, T)}.

%%
%% 1. Echo worker (fan-in)
%%

echo_worker(Ctx, Dest, Tag, S0) ->
    St0 = #{seq => 0, out => #{}, track => track_new(), lat => [], nlat => 0,
            sent => 0, bytes => 0, rand => S0, timeout => false},
    St = echo_loop(Ctx, Dest, Tag, St0),
    T = maps:get(track, St),
    #{kind => fan_in, sent => maps:get(sent, St), bytes => maps:get(bytes, St),
      received => maps:get(count, T),
      lost => maps:get(gaps, T) + map_size(maps:get(out, St)),
      dup => maps:get(dup, T), reordered => maps:get(reordered, T),
      altered => maps:get(altered, T), timeout => maps:get(timeout, St),
      lat => maps:get(lat, St)}.

echo_loop(Ctx, Dest, Tag, St0) ->
    St = echo_fill(Ctx, Dest, Tag, St0),
    case map_size(maps:get(out, St)) of
        0 -> St;  % the deadline has passed and everything came back
        _ ->
            receive
                {Tag, Seq, _} = Reply ->
                    echo_loop(Ctx, Dest, Tag, echo_got(Seq, Reply, St))
            after ?REPLY_TIMEOUT ->
                St#{timeout := true}
            end
    end.

echo_fill(Ctx, Dest, Tag, St = #{out := Out, seq := Seq, rand := S}) ->
    case map_size(Out) < ?WINDOW andalso now_ms() < Ctx#ctx.deadline of
        false -> St;
        true ->
            {P, S1} = payload(S, Ctx#ctx.mode, Ctx#ctx.release >= 29),
            Msg = {Tag, Seq + 1, P},
            Dest ! Msg,
            echo_fill(Ctx, Dest, Tag,
                      St#{seq := Seq + 1, rand := S1,
                          out := Out#{Seq + 1 => {Msg, now_us()}},
                          sent := maps:get(sent, St) + 1,
                          bytes := maps:get(bytes, St) + erlang:external_size(Msg)})
    end.

echo_got(Seq, Reply, St = #{out := Out, track := T}) ->
    case maps:take(Seq, Out) of
        {{Msg, T0}, Out1} ->
            T1 = track(Seq, T),
            T2 = case Reply =:= Msg of
                     true -> T1;
                     false -> T1#{altered := maps:get(altered, T1) + 1}
                 end,
            add_latency(now_us() - T0, St#{out := Out1, track := T2});
        error ->
            St#{track := track(Seq, T)}
    end.

add_latency(Us, St = #{lat := L, nlat := N}) when N < ?LAT_SAMPLES ->
    St#{lat := [Us | L], nlat := N + 1};
add_latency(_, St) ->
    St.

%%
%% 3. Relay worker and sinks
%%

relay_worker(Ctx, Route, Dest, Tag, Recs, S0) ->
    St0 = #{seq => 0, out => #{}, lat => [], nlat => 0, sent => 0, bytes => 0,
            rand => S0, timeout => false},
    St = relay_loop(Ctx, Route, Dest, Tag, Recs, St0),
    Last = maps:get(seq, St),
    route_send(Route, Dest, {Tag, eos, Last}),
    EosAcked = receive {ack, Tag, eos} -> true after ?REPLY_TIMEOUT -> false end,
    #{kind => relay, tag => Tag, last => Last, eos_acked => EosAcked,
      unacked => map_size(maps:get(out, St)), sent => maps:get(sent, St),
      bytes => maps:get(bytes, St), timeout => maps:get(timeout, St),
      lat => maps:get(lat, St)}.

relay_loop(Ctx, Route, Dest, Tag, Recs, St0) ->
    St = relay_fill(Ctx, Route, Dest, Tag, Recs, St0),
    case map_size(maps:get(out, St)) of
        0 -> St;
        _ ->
            receive
                {ack, Tag, Seq} ->
                    #{out := Out} = St,
                    St1 = case maps:take(Seq, Out) of
                              {T0, Out1} -> add_latency(now_us() - T0, St#{out := Out1});
                              error -> St
                          end,
                    relay_loop(Ctx, Route, Dest, Tag, Recs, St1)
            after ?REPLY_TIMEOUT ->
                St#{timeout := true}
            end
    end.

relay_fill(Ctx, Route, Dest, Tag, Recs, St = #{out := Out, seq := Seq, rand := S}) ->
    case map_size(Out) < ?WINDOW andalso now_ms() < Ctx#ctx.deadline of
        false -> St;
        true ->
            {P, S1} = payload(S, Ctx#ctx.mode, Recs),
            Msg = {Tag, Seq + 1, {digest(P), P}},
            route_send(Route, Dest, Msg),
            relay_fill(Ctx, Route, Dest, Tag, Recs,
                       St#{seq := Seq + 1, rand := S1,
                           out := Out#{Seq + 1 => now_us()},
                           sent := maps:get(sent, St) + 1,
                           bytes := maps:get(bytes, St) + erlang:external_size(Msg)})
    end.

%% A relay forwards the third element of {relay, Dest, Msg} to Dest.
route_send([R1], Dest, Msg) ->
    R1 ! {relay, Dest, Msg};
route_send([R1, R2], Dest, Msg) ->
    R1 ! {relay, R2, {relay, Dest, Msg}}.

sink_name(J) ->
    list_to_atom("stress_sink_" ++ integer_to_list(J)).

start_sink(J) ->
    Name = sink_name(J),
    Pid = spawn(fun() -> sink_loop(Name, alias(), #{}, 0) end),
    true = register(Name, Pid),
    {Name, Pid}.

%% Receives relayed streams from the other BEAM nodes and acks each
%% message to the worker that sent it.
sink_loop(Name, Alias, Streams, Junk) ->
    receive
        {Tag = {relay, _, Worker, _}, eos, Last} ->
            Worker ! {ack, Tag, eos},
            T = maps:get(Tag, Streams, track_new()),
            sink_loop(Name, Alias, Streams#{Tag => T#{eos := Last}}, Junk);
        {Tag = {relay, _, Worker, _}, Seq, {Hash, P}} when is_integer(Seq) ->
            Worker ! {ack, Tag, Seq},
            T = track(Seq, maps:get(Tag, Streams, track_new())),
            T1 = case digest(P) of
                     Hash -> T;
                     _ -> T#{altered := maps:get(altered, T) + 1}
                 end,
            sink_loop(Name, Alias, Streams#{Tag => T1}, Junk);
        {get_alias, From} ->
            From ! {sink_alias, Name, self(), Alias},
            sink_loop(Name, Alias, Streams, Junk);
        {report, From, Ref} ->
            From ! {Ref, Streams, Junk},
            sink_loop(Name, Alias, Streams, Junk);
        _ ->
            sink_loop(Name, Alias, Streams, Junk + 1)
    end.

%%
%% 2. Fan-out receivers
%%

start_receiver() ->
    Pid = spawn(fun() -> receiver_loop(alias(), #{}, 0) end),
    Pid ! {get_alias, self()},
    receive {receiver_alias, Pid, Alias} -> {Pid, Alias} end.

receiver_loop(Alias, Streams, Junk) ->
    receive
        {get_alias, From} ->
            From ! {receiver_alias, self(), Alias},
            receiver_loop(Alias, Streams, Junk);
        {expect, From, Ref, Expected, Until} ->
            {Streams1, Junk1} = receiver_wait(Expected, Until, Streams, Junk),
            From ! {Ref, Streams1, Junk1},
            receiver_loop(Alias, Streams1, Junk1);
        Msg ->
            {Streams1, Junk1} = receiver_got(Msg, Streams, Junk),
            receiver_loop(Alias, Streams1, Junk1)
    end.

receiver_got({Tag, eos, Last}, Streams, Junk) ->
    T = maps:get(Tag, Streams, track_new()),
    {Streams#{Tag => T#{eos := Last}}, Junk};
receiver_got({Tag, Seq, {Hash, P}}, Streams, Junk) when is_integer(Seq) ->
    T = track(Seq, maps:get(Tag, Streams, track_new())),
    T1 = case digest(P) of
             Hash -> T;
             _ -> T#{altered := maps:get(altered, T) + 1}
         end,
    {Streams#{Tag => T1}, Junk};
receiver_got(_, Streams, Junk) ->
    {Streams, Junk + 1}.

%% Receive until every expected stream has its end marker, or Until.
receiver_wait(Expected, Until, Streams, Junk) ->
    Done = lists:all(fun(Tag) -> maps:get(eos, maps:get(Tag, Streams, track_new())) =/= none end,
                     Expected),
    case Done of
        true -> {Streams, Junk};
        false ->
            receive
                Msg when element(1, Msg) =/= expect ->
                    {S1, J1} = receiver_got(Msg, Streams, Junk),
                    receiver_wait(Expected, Until, S1, J1)
            after max(0, Until - now_ms()) ->
                {Streams, Junk}
            end
    end.

%%
%% 4. Call worker
%%

call_worker(Ctx, Py, Tag, S0) ->
    call_loop(Ctx, Py, Tag, 1, S0, #{kind => calls, calls => 0, ok => 0, altered => 0,
                                     unanswered => 0, failed => 0, lat => [], nlat => 0}).

call_loop(Ctx, Py, Tag, Seq, S, Acc) ->
    case now_ms() < Ctx#ctx.deadline of
        false -> maps:remove(nlat, Acc);
        true ->
            {P, S1} = payload(S, Ctx#ctx.mode, Ctx#ctx.release >= 29),
            Msg = {Tag, Seq, P},
            T0 = now_us(),
            Key = try gen_server:call({stress_gen, Py}, Msg, ?REPLY_TIMEOUT) of
                      Msg -> ok;
                      _ -> altered
                  catch
                      exit:{timeout, _} -> unanswered;
                      _:_ -> failed
                  end,
            Acc1 = Acc#{calls := maps:get(calls, Acc) + 1, Key := maps:get(Key, Acc) + 1},
            Acc2 = case Key of
                       ok -> add_latency(now_us() - T0, Acc1);
                       _ -> Acc1
                   end,
            call_loop(Ctx, Py, Tag, Seq + 1, S1, Acc2)
    end.

%%
%% 5. Signal churn
%%

-define(SCRIPTS, {link_unlink, monitor_demonitor, monitor_exit, link_exit_trap,
                  erl_link_dies, py_link_dies, py_link_unlink, py_monitors_erl,
                  py_monitor_then_exit, monitor_dead, link_dead}).

churn_worker(Ctx, S0) ->
    churn_loop(Ctx, S0, #{kind => signals, runs => 0, ok => 0, errors => [], nerrors => 0}).

churn_loop(Ctx, S0, Acc) ->
    case now_ms() < Ctx#ctx.deadline of
        false -> Acc;
        true ->
            {Script, S1} = pick(tuple_to_list(?SCRIPTS), S0),
            {Py, S2} = pick(Ctx#ctx.pys, S1),
            {Reason, S3} = reason(S2, allows_normal(Script)),
            {Target, S4} = pick(maps:get(targets, maps:get(Py, Ctx#ctx.infos)), S3),
            {Anchor, S5} = pick(Ctx#ctx.anchors, S4),
            Res = try
                      script(Script, Py, Reason, Target, Anchor)
                  catch
                      C:E -> {error, {C, E}}
                  end,
            Acc1 = Acc#{runs := maps:get(runs, Acc) + 1},
            Acc2 = case Res of
                       ok -> Acc1#{ok := maps:get(ok, Acc1) + 1};
                       {error, What} -> add_error({Script, What}, Acc1)
                   end,
            churn_loop(Ctx, S5, Acc2)
    end.

add_error(E, Acc = #{errors := Es, nerrors := N}) when N < ?MAX_ERRORS ->
    Acc#{errors := [E | Es], nerrors := N + 1};
add_error(_, Acc) ->
    Acc#{nerrors := maps:get(nerrors, Acc) + 1}.

%% Scripts whose Python process must be killed by the reason cannot use
%% 'normal'.
allows_normal(Script) ->
    lists:member(Script, [monitor_exit, link_exit_trap, py_monitors_erl,
                          py_monitor_then_exit]).

%% A link and its removal, from Erlang, to a long-lived Python process.
script(link_unlink, _Py, _R, T, _A) ->
    in_proc(fun() ->
                    true = link(T),
                    true = unlink(T),
                    expect(not lists:member(T, links()), still_linked)
            end);
%% A monitor and its removal, from Erlang, on a long-lived Python process.
script(monitor_demonitor, _Py, _R, T, _A) ->
    in_proc(fun() ->
                    M = monitor(process, T),
                    expect(demonitor(M, [flush, info]), monitor_fired)
            end);
%% A spawned Python process exits as told: exactly one 'DOWN'.
script(monitor_exit, Py, R, _T, _A) ->
    {P, M} = spawn_monitor(Py, stress_py, worker, []),
    P ! {exit, R},
    expect_down(M, P, R);
%% Linked from Erlang (spawn_link), trapping exits: one 'EXIT', one 'DOWN'.
script(link_exit_trap, Py, R, _T, _A) ->
    in_proc(fun() ->
                    process_flag(trap_exit, true),
                    P = spawn_link(Py, stress_py, worker, []),
                    M = monitor(process, P),
                    P ! {exit, R},
                    Exit = receive {'EXIT', P, R1} -> expect(R1 =:= R, wrong_exit_reason)
                           after ?REPLY_TIMEOUT -> {error, missing_exit}
                           end,
                    all_ok([Exit, expect_down(M, P, R),
                            receive {'EXIT', P, _} -> {error, extra_exit} after 0 -> ok end])
            end);
%% An Erlang process links to a Python process and dies: the Python
%% process dies with the same reason.
script(erl_link_dies, Py, R, _T, _A) ->
    {P, M} = spawn_monitor(Py, stress_py, worker, []),
    spawn(fun() -> link(P), exit(R) end),
    expect_down(M, P, R);
%% The Python process links to an Erlang process that then dies.
script(py_link_dies, Py, R, _T, _A) ->
    {P, M} = spawn_monitor(Py, stress_py, worker, []),
    {E, Me} = spawn_monitor(
                fun() ->
                        P ! {link, self()},
                        receive {linked, P} -> ok after ?REPLY_TIMEOUT -> exit(no_linked) end,
                        case lists:member(P, links()) of
                            true -> exit(R);
                            false -> exit(not_linked)
                        end
                end),
    ErlSide = receive {'DOWN', Me, process, E, Why} -> expect(Why =:= R, {erlang_side, Why})
              after ?REPLY_TIMEOUT -> {error, erlang_side_hangs}
              end,
    all_ok([ErlSide, expect_down(M, P, R)]);
%% The Python process links to an Erlang process and unlinks again.
script(py_link_unlink, Py, _R, _T, _A) ->
    in_proc(fun() ->
                    {P, M} = spawn_monitor(Py, stress_py, worker, []),
                    P ! {link, self()},
                    Linked = receive {linked, P} -> expect(lists:member(P, links()), not_linked)
                             after ?REPLY_TIMEOUT -> {error, no_linked}
                             end,
                    P ! {unlink, self()},
                    Unlinked = receive {unlinked, P} -> expect(not lists:member(P, links()), still_linked)
                               after ?REPLY_TIMEOUT -> {error, no_unlinked}
                               end,
                    P ! {exit, normal},
                    all_ok([Linked, Unlinked, expect_down(M, P, normal)])
            end);
%% The Python process monitors an Erlang process that then dies: it sees
%% exactly one 'DOWN' and forwards it as {py_down, ...}.
script(py_monitors_erl, Py, R, _T, _A) ->
    {P, M} = spawn_monitor(Py, stress_py, worker, []),
    E = spawn(fun() -> receive {die, Why} -> exit(Why) after ?REPLY_TIMEOUT -> exit(timeout) end end),
    P ! {monitor, E, self()},
    Mon = receive {monitoring, P, E} -> ok after ?REPLY_TIMEOUT -> {error, no_monitoring} end,
    E ! {die, R},
    Down = receive {py_down, P, E, R1} -> expect(R1 =:= R, wrong_py_down_reason)
           after ?REPLY_TIMEOUT -> {error, missing_py_down}
           end,
    P ! {exit, normal},
    Own = expect_down(M, P, normal),
    %% Everything P sent came before its own 'DOWN': a duplicate is here.
    Dup = receive {py_down, P, E, _} -> {error, extra_py_down} after 0 -> ok end,
    all_ok([Mon, Down, Own, Dup]);
%% The Python process monitors a long-lived Erlang process and exits: the
%% monitor must go away with it.
script(py_monitor_then_exit, Py, R, _T, A) ->
    {P, M} = spawn_monitor(Py, stress_py, worker, []),
    P ! {monitor, A, self()},
    Mon = receive {monitoring, P, A} -> ok after ?REPLY_TIMEOUT -> {error, no_monitoring} end,
    Seen = eventually(fun() -> lists:member(P, monitored_by(A)) end, monitor_not_seen),
    P ! {exit, R},
    Down = expect_down(M, P, R),
    Gone = eventually(fun() -> not lists:member(P, monitored_by(A)) end, monitor_left),
    all_ok([Mon, Seen, Down, Gone]);
%% A monitor on a Python process that is gone fires at once: noproc.
script(monitor_dead, Py, _R, _T, _A) ->
    {P, M} = spawn_monitor(Py, stress_py, worker, []),
    P ! {exit, normal},
    First = expect_down(M, P, normal),
    M2 = monitor(process, P),
    all_ok([First, expect_down(M2, P, noproc)]);
%% A link to a Python process that is gone: exit signal noproc.
script(link_dead, Py, _R, _T, _A) ->
    in_proc(fun() ->
                    process_flag(trap_exit, true),
                    {P, M} = spawn_monitor(Py, stress_py, worker, []),
                    P ! {exit, normal},
                    First = expect_down(M, P, normal),
                    true = link(P),
                    Exit = receive {'EXIT', P, Why} -> expect(Why =:= noproc, {link_exit, Why})
                           after ?REPLY_TIMEOUT -> {error, missing_noproc_exit}
                           end,
                    all_ok([First, Exit])
            end).

expect(true, _) -> ok;
expect(false, What) -> {error, What}.

all_ok(Results) ->
    case [E || {error, _} = E <- Results] of
        [] -> ok;
        [E | _] -> E
    end.

%% Run Fun in a new process; its result, or why it failed.
in_proc(Fun) ->
    {P, M} = spawn_monitor(fun() -> exit({result, Fun()}) end),
    receive
        {'DOWN', M, process, P, {result, R}} -> R;
        {'DOWN', M, process, P, Other} -> {error, {crashed, Other}}
    after ?REPLY_TIMEOUT * 2 ->
        exit(P, kill),
        {error, hangs}
    end.

%% Exactly one 'DOWN' with reason R (a second one would follow at once).
expect_down(M, P, R) ->
    receive
        {'DOWN', M, process, P, R1} ->
            case R1 =:= R of
                true ->
                    receive {'DOWN', M, _, _, _} -> {error, extra_down} after 0 -> ok end;
                false ->
                    {error, {wrong_down_reason, short(R1), short(R)}}
            end
    after ?REPLY_TIMEOUT ->
        {error, missing_down}
    end.

eventually(Fun, What) ->
    eventually(Fun, What, now_ms() + 10000).

eventually(Fun, What, Until) ->
    case Fun() of
        true -> ok;
        false ->
            case now_ms() < Until of
                true -> timer:sleep(5), eventually(Fun, What, Until);
                false -> {error, What}
            end
    end.

links() ->
    {links, L} = process_info(self(), links),
    L.

monitored_by(P) ->
    case process_info(P, monitored_by) of
        {monitored_by, L} -> L;
        undefined -> []
    end.

%% A long-lived process for Python processes to monitor.
anchor() ->
    receive stop -> ok end.

%% A short form of a term for error messages.
short(T) when is_binary(T), byte_size(T) > 32 -> {binary, byte_size(T)};
short(T) when is_list(T) -> {list, erlang:phash2(T)};
short(T) when is_tuple(T), tuple_size(T) > 0, is_atom(element(1, T)) -> {element(1, T), erlang:phash2(T)};
short(T) -> T.

reason(S, AllowNormal) ->
    Reasons = [boom,
               {shutdown, stress},
               {big, binary:copy(<<"r">>, 200000)},
               {list, lists:seq(1, 2000)},
               'причина',
               #{why => [1, 2, 3], <<"k">> => {}},
               {nested, [a, {b, [c]}, <<1:3>>]}]
        ++ [normal || AllowNormal],
    pick(Reasons, S).

%%
%% Summary
%%

summarize(Ctx, Sinks, Receivers, St, Timeout) ->
    T1 = erlang:statistics(scheduler_wall_time),
    Elapsed = now_ms() - maps:get(start, St),
    Results = maps:get(results, St),
    Until = now_ms() + Timeout,
    FanOut = fan_out_check(Receivers, maps:get(py_reports, St), Until),
    Relay = relay_report(Sinks),
    #{node => Ctx#ctx.me,
      release => Ctx#ctx.release,
      elapsed_ms => Elapsed,
      schedulers => schedulers(),
      sched_util => sched_util(maps:get(sched0, St), T1),
      nodedown => maps:get(nodedown, St),
      stuck_workers => length(maps:get(stuck, St, [])),
      crashed => [R || R = #{kind := crashed} <- Results],
      fan_in => sum_kind(fan_in, Results),
      relay_sent => [maps:remove(lat, R) || R = #{kind := relay} <- Results],
      relay_lat => latency([L || #{kind := relay, lat := Ls} <- Results, L <- Ls]),
      relay_recv => Relay,
      fan_out => FanOut,
      calls => sum_kind(calls, Results),
      rpc => [{Py, C} || {rpc, Py, C} <- maps:get(py_reports, St)],
      signals => sum_kind(signals, Results),
      leftovers => leftovers(Ctx, Sinks, Receivers),
      py_state => py_states(Ctx)}.

sum_kind(Kind, Results) ->
    Rs = [R || R = #{kind := K} <- Results, K =:= Kind],
    Lat = [L || #{lat := Ls} <- Rs, L <- Ls],
    Sum = lists:foldl(
            fun(R, Acc) ->
                    maps:fold(fun(K, V, A) when is_integer(V) -> A#{K => V + maps:get(K, A, 0)};
                                 (errors, V, A) -> A#{errors => V ++ maps:get(errors, A, [])};
                                 (timeout, true, A) -> A#{timeouts => 1 + maps:get(timeouts, A, 0)};
                                 (_, _, A) -> A
                              end, Acc, R)
            end, #{workers => length(Rs)}, Rs),
    Sum#{lat => latency(Lat)}.

latency([]) ->
    #{n => 0};
latency(Samples) ->
    Sorted = lists:sort(Samples),
    N = length(Sorted),
    #{n => N,
      p50_us => lists:nth(max(1, (N * 50) div 100), Sorted),
      p99_us => lists:nth(max(1, (N * 99) div 100), Sorted),
      max_us => lists:last(Sorted)}.

relay_report(Sinks) ->
    lists:foldl(
      fun({_, Pid}, Acc) ->
              Ref = make_ref(),
              Pid ! {report, self(), Ref},
              receive
                  {Ref, Streams, Junk} ->
                      Acc#{junk => Junk + maps:get(junk, Acc),
                           streams => maps:merge(
                                        maps:get(streams, Acc),
                                        maps:map(fun(_, T) -> stream_summary(T) end, Streams))}
              after 20000 -> Acc#{junk => maps:get(junk, Acc) + 1000000}
              end
      end, #{junk => 0, streams => #{}}, Sinks).

%% Join what the Python senders say they sent with what the receivers got.
fan_out_check(Receivers, Reports, Until) ->
    Sent = lists:append([Streams || {fan_out, _, Streams} <- Reports]),
    ByReceiver = lists:foldl(
                   fun({Tag, Pid, Last}, Acc) ->
                           maps:update_with(Pid, fun(L) -> [{Tag, Last} | L] end,
                                            [{Tag, Last}], Acc)
                   end, #{}, Sent),
    Checks = [begin
                  Expected = maps:get(Pid, ByReceiver, []),
                  Ref = make_ref(),
                  Pid ! {expect, self(), Ref, [T || {T, _} <- Expected], Until},
                  receive
                      {Ref, Streams, Junk} -> {Expected, Streams, Junk}
                  after max(0, Until - now_ms()) + 5000 -> {Expected, #{}, 1000000}
                  end
              end || {Pid, _Alias} <- Receivers],
    lists:foldl(
      fun({Expected, Streams, Junk}, Acc) ->
              Known = maps:from_list(Expected),
              Unexpected = [T || T <- maps:keys(Streams), not is_map_key(T, Known)],
              lists:foldl(
                fun({Tag, Last}, A) ->
                        T = maps:get(Tag, Streams, track_new()),
                        Sum = stream_summary(T),
                        A#{streams => maps:get(streams, A) + 1,
                           received => maps:get(received, A) + maps:get(count, Sum),
                           lost => maps:get(lost, A) + lost(T, Last),
                           no_eos => maps:get(no_eos, A) + (case maps:get(eos, Sum) of true -> 0; false -> 1 end),
                           dup => maps:get(dup, A) + maps:get(dup, Sum),
                           reordered => maps:get(reordered, A) + maps:get(reordered, Sum),
                           altered => maps:get(altered, A) + maps:get(altered, Sum)}
                end,
                Acc#{junk => maps:get(junk, Acc) + Junk,
                     unexpected => maps:get(unexpected, Acc) + length(Unexpected)},
                Expected)
      end,
      #{reports => length([x || {fan_out, _, _} <- Reports]), streams => 0, received => 0,
        lost => 0, no_eos => 0, dup => 0, reordered => 0, altered => 0, junk => 0,
        unexpected => 0},
      Checks).

%% Links, monitors and monitored_by of this node's long-lived processes
%% (and rex) that still point at a Pyrlang node.
leftovers(Ctx, Sinks, Receivers) ->
    Pys = Ctx#ctx.pys,
    Procs = [?COORD, rex] ++ [P || {_, P} <- Sinks] ++ [P || {P, _} <- Receivers]
        ++ Ctx#ctx.anchors,
    lists:append(
      [[{Proc, Item, What}
        || {Item, Items} <- info_of(Proc), What <- Items, on_py_node(What, Pys)]
       || Proc <- Procs]).

info_of(Name) when is_atom(Name) ->
    info_of(whereis(Name));
info_of(Pid) when is_pid(Pid) ->
    case process_info(Pid, [links, monitors, monitored_by]) of
        undefined -> [];
        Info -> Info
    end;
info_of(_) ->
    [].

on_py_node(P, Pys) when is_pid(P) -> lists:member(node(P), Pys);
on_py_node({process, P}, Pys) when is_pid(P) -> lists:member(node(P), Pys);
on_py_node({process, {_, Node}}, Pys) -> lists:member(Node, Pys);
on_py_node(_, _) -> false.

%% What the Pyrlang nodes say about their long-lived processes.
py_states(Ctx) ->
    [begin
         {stress_ctl, Py} ! {state, self()},
         receive {py_state, Py, State} -> {Py, State}
         after 20000 -> {Py, no_answer}
         end
     end || Py <- Ctx#ctx.pys].

%% Utilisation of each normal scheduler since go().
sched_util(T0, T1) ->
    N = schedulers(),
    [begin
         {I, A0, W0} = lists:keyfind(I, 1, T0),
         {I, A1, W1} = lists:keyfind(I, 1, T1),
         case W1 - W0 of
             0 -> 0.0;
             D -> (A1 - A0) / D
         end
     end || I <- lists:seq(1, N)].

%%
%% Payload mix
%%

-define(SMALL_KINDS, [int, neg_int, int32, bignum, float, atom, uatom, bin,
                      bitstr, string, ustring, improper, tuple, list, map,
                      big_map, pid, port, ref, export, special, mixed]).
-define(FULL_KINDS, [large_bin, huge_bignum, long_string, deep_map,
                     deep_list, many_atoms]).

%% A payload drawn by the random state S: {Term, S1}. Recs: native
%% records may be part of it (both ends are OTP 29).
payload(S, Mode, Recs) ->
    Kinds = ?SMALL_KINDS ++ case Mode of full -> ?FULL_KINDS; small -> [] end
        ++ case Recs of true -> [record]; false -> [] end,
    {Kind, S1} = pick(Kinds, S),
    gen(Kind, S1, Mode).

pick(List, S) ->
    {I, S1} = rand:uniform_s(length(List), S),
    {lists:nth(I, List), S1}.

gen(int, S, _) ->
    {X, S1} = rand:uniform_s(256, S),
    {X - 1, S1};
gen(neg_int, S, _) ->
    {X, S1} = rand:uniform_s(1 bsl 31, S),
    {-X, S1};
gen(int32, S, _) ->
    {X, S1} = rand:uniform_s(1 bsl 32, S),
    {X - (1 bsl 31), S1};
gen(bignum, S, _) ->
    {B, S1} = rand:uniform_s(2000, S),
    {X, S2} = rand:uniform_s(1 bsl 62, S1),
    {Neg, S3} = pick([1, -1], S2),
    {Neg * ((1 bsl (B + 31)) + X), S3};
gen(huge_bignum, S, _) ->
    {Neg, S1} = pick([1, -1], S),
    {Neg * ((1 bsl 65536) - 12345), S1};
gen(float, S, _) ->
    {F, S1} = rand:uniform_real_s(S),
    pick([F, -F * 1.0e300, 0.0, neg_zero(), 2.2250738585072014e-308, 1.5], S1);
gen(atom, S, _) ->
    pick([ok, error, true, false, undefined, '', 'with space', stress_atom], S);
gen(uatom, S, _) ->
    pick(['атом', 'λx', binary_to_atom(<<"🙂"/utf8>>, utf8),
          list_to_atom(lists:duplicate(255, $x)),
          list_to_atom(lists:duplicate(255, 16#1F600))], S);
gen(bin, S, _) ->
    {N, S1} = rand:uniform_s(1025, S),
    {B, S2} = rand:bytes_s(N - 1, S1),
    {B, S2};
gen(large_bin, S, _) ->
    {N, S1} = pick([65535, 65536, 65537, 100000, 1 bsl 20, 1 bsl 20, 8 bsl 20], S),
    {big_binary(N), S1};
gen(bitstr, S, M) ->
    {B, S1} = gen(bin, S, M),
    {N, S2} = rand:uniform_s(7, S1),
    {<<B/binary, 5:N>>, S2};
gen(string, S, _) ->
    {N, S1} = rand:uniform_s(300, S),
    {[I rem 256 || I <- lists:seq(1, N)], S1};
gen(long_string, S, _) ->
    pick([lists:duplicate(65535, $a), lists:duplicate(65536, $b)], S);
gen(ustring, S, _) ->
    pick([[16#1F600, $a, 16#3B1, 0], [256], "abc" ++ [1000]], S);
gen(improper, S, _) ->
    pick([[a | b], [1, 2 | 3.0], [x | <<>>], [[] | {}]], S);
gen(tuple, S, M) ->
    {A, S1} = gen(int, S, M),
    {B, S2} = gen(atom, S1, M),
    {{A, B, {}, [], {[]}}, S2};
gen(list, S, M) ->
    {N, S1} = rand:uniform_s(20, S),
    gen_n(N, [int, atom, bin, float, string], S1, M);
gen(map, S, M) ->
    {V, S1} = gen(list, S, M),
    {K, S2} = gen(int, S1, M),
    pick([#{a => V, b => K, 'ключ' => {}},
          #{K => V, K + 1000 => []},
          #{<<"k">> => V, <<>> => K},
          #{{a, K} => V, {} => #{}}], S2);
gen(big_map, S, _) ->
    {N, S1} = rand:uniform_s(200, S),
    {maps:from_list([{list_to_atom("k" ++ integer_to_list(I)), I} || I <- lists:seq(1, N)]), S1};
gen(deep_map, S, _) ->
    {lists:foldl(fun(I, Acc) -> #{I => Acc} end, leaf, lists:seq(1, 1000)), S};
gen(deep_list, S, _) ->
    {lists:foldl(fun(_, Acc) -> [Acc] end, [], lists:seq(1, 1000)), S};
gen(many_atoms, S, _) ->
    {[list_to_atom("stress_" ++ integer_to_list(I)) || I <- lists:seq(1, 2000)], S};
gen(pid, S, _) ->
    pick([self(), v4_pid()], S);
gen(port, S, _) ->
    {v4_port(), S};
gen(ref, S, _) ->
    pick([make_ref(), v4_ref()], S);
gen(export, S, _) ->
    pick([fun lists:map/2, fun erlang:phash2/1, fun ?MODULE:verify/2], S);
gen(special, S, _) ->
    pick([[], <<>>, {}, #{}, true, false, undefined, nil], S);
gen(record, S, M) ->
    {X, S1} = gen(tuple, S, M),
    {record_payload(X), S1};
gen(mixed, S, M) ->
    gen_n(5, [int, bignum, atom, uatom, bin, bitstr, string, improper, pid, ref, export], S, M).

gen_n(N, Kinds, S, M) ->
    lists:foldl(fun(_, {Acc, S0}) ->
                        {Kind, S1} = pick(Kinds, S0),
                        {T, S2} = gen(Kind, S1, M),
                        {[T | Acc], S2}
                end, {[], S}, lists:seq(1, N)).

big_binary(N) ->
    Block = list_to_binary([I rem 251 || I <- lists:seq(0, 1023)]),
    Whole = binary:copy(Block, N div 1024),
    Rest = binary:part(Block, 0, N rem 1024),
    <<Whole/binary, Rest/binary>>.

neg_zero() ->
    binary_to_term(<<131, 70, 16#80, 0:56>>).

%% SMALL_ATOM_UTF8_EXT of a node name.
node_ext(Name) ->
    B = atom_to_binary(Name, utf8),
    <<119, (byte_size(B)):8, B/binary>>.

%% NEW_PID_EXT, V4_PORT_EXT and a 5-word NEWER_REFERENCE_EXT of another
%% node, with values that need the V4 encodings.
v4_pid() ->
    binary_to_term(<<131, 88, (node_ext(?GHOST))/binary, 16#80000001:32, 16#FFFFFFFF:32,
                     16#ABCDEF01:32>>).

v4_port() ->
    binary_to_term(<<131, 120, (node_ext(?GHOST))/binary, 16#123456789ABCDEF:64,
                     16#ABCDEF01:32>>).

v4_ref() ->
    binary_to_term(<<131, 90, 5:16, (node_ext(?GHOST))/binary, 16#ABCDEF01:32,
                     1:32, 2:32, 3:32, 4:32, 5:32>>).

now_ms() ->
    erlang:monotonic_time(millisecond).

now_us() ->
    erlang:monotonic_time(microsecond).
