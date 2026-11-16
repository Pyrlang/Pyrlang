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

%% Overload and fault roles of the BEAM nodes in test_overload.py (plan
%% step PYRL-23). pytest calls them through py_eval. Each role has one
%% coordinator process, registered as ?COORD.
%%
%% Flooder: every scheduler sends {Tag, Seq, Bin} to overload_slow (a slow
%%   Python consumer) on each Pyrlang node, as fast as it can; the node runs
%%   with a small +zdbbl and counts busy_dist_port events.
%%     flood_setup(Cfg), flood_go(), flood_result(Ms, Path)
%% Sink: overload_sink takes the streams the Pyrlang nodes flood it with.
%%     sink_setup(Cfg), sink_go(), sink_result(Ms, Path)
%% Prober: an unloaded node measures round trips to stress_echo on each
%%   Pyrlang node.
%%     probe_start(Pys), probe_result(Path)
%% Victim: the node that a fault hits. Python processes link to and
%%   monitor its anchors; it runs echo traffic with the Pyrlang nodes.
%%     victim_setup(Cfg), victim_go(), victim_result(Ms, Path)
%%     exchange(Pys, N) after reconnecting; reborn(Cfg), reborn_check(Ms)
%%     after a restart under the same name.
%%
%% Bin is <<Crc:32, Rest/binary>> with Crc = erlang:crc32(Rest), so a
%% receiver on either side can tell whether it was altered.

-module(overload_driver).

-export([flood_setup/1, flood_go/0, flood_result/2,
         sink_setup/1, sink_go/0, sink_result/2,
         probe_start/1, probe_result/1,
         victim_setup/1, victim_go/0, victim_result/2,
         exchange/2, reborn/1, reborn_check/1]).

-define(COORD, overload_coord).
-define(WINDOW, 8).
-define(REPLY_TIMEOUT, 30000).
-define(LAT_SAMPLES, 20000).
%% Payloads per pool; drawn at random for each message.
-define(POOL, 64).

%%
%% Shared
%%

now_ms() -> erlang:monotonic_time(millisecond).
now_us() -> erlang:monotonic_time(microsecond).

schedulers() -> erlang:system_info(schedulers_online).

%% Binaries of 512..4095 bytes with their CRC in front.
pool(Seed) ->
    S0 = rand:seed_s(exsss, {Seed, 17, 4}),
    {Bins, _} = lists:foldl(
                  fun(_, {Acc, S}) ->
                          {N, S1} = rand:uniform_s(3584, S),
                          {Rest, S2} = rand:bytes_s(511 + N, S1),
                          {[<<(erlang:crc32(Rest)):32, Rest/binary>> | Acc], S2}
                  end, {[], S0}, lists:seq(1, ?POOL)),
    list_to_tuple(Bins).

pick(Pool) ->
    element(rand:uniform(tuple_size(Pool)), Pool).

intact(<<Crc:32, Rest/binary>>) -> erlang:crc32(Rest) =:= Crc;
intact(_) -> false.

%% Start Fun as the registered coordinator; ok once Fun said ready.
start_coord(Fun) ->
    Caller = self(),
    %% A test may set a role up again (a second flood): the old one goes.
    kill_registered(?COORD),
    kill_registered(overload_sink),
    {Pid, M} = spawn_monitor(fun() -> register(?COORD, self()), Fun(Caller) end),
    receive
        {Pid, ready} -> demonitor(M, [flush]), ok;
        {Pid, failed, Why} -> demonitor(M, [flush]), {error, Why};
        {'DOWN', M, process, Pid, Why} -> {error, {crashed, Why}}
    after 60000 -> {error, setup_timeout}
    end.

kill_registered(Name) ->
    case whereis(Name) of
        undefined -> ok;
        Pid ->
            M = monitor(process, Pid),
            exit(Pid, kill),
            receive {'DOWN', M, process, Pid, _} -> ok end
    end.

call_coord(Request, Timeout) ->
    Ref = make_ref(),
    ?COORD ! {Request, self(), Ref},
    receive {Ref, Reply} -> Reply
    after Timeout -> {error, timeout}
    end.

write(Path, Term) ->
    ok = file:write_file(Path, term_to_binary(Term)).

latency([]) -> #{n => 0};
latency(Samples) ->
    Sorted = lists:sort(Samples),
    N = length(Sorted),
    #{n => N,
      p50_us => lists:nth(max(1, (N * 50) div 100), Sorted),
      p99_us => lists:nth(max(1, (N * 99) div 100), Sorted),
      max_us => lists:last(Sorted)}.

%% Infos of the Pyrlang nodes (stress_ctl answers {info, From}).
py_infos(Pys) ->
    [{stress_ctl, Py} ! {info, self()} || Py <- Pys],
    lists:foldl(fun(Py, Acc) ->
                        receive {stress_info, Py, Info} -> Acc#{Py => Info}
                        after 20000 -> exit({no_stress_info, Py})
                        end
                end, #{}, Pys).

%% Stream tracking, in order per Tag.
track_new() -> #{next => 1, count => 0, lost => 0, dup => 0, altered => 0, eos => none}.

track(Seq, Bin, T = #{next := Next, count := C}) ->
    T1 = if Seq =:= Next -> T#{next := Next + 1, count := C + 1};
            Seq > Next -> T#{next := Seq + 1, count := C + 1,
                             lost := maps:get(lost, T) + (Seq - Next)};
            true -> T#{dup := maps:get(dup, T) + 1}
         end,
    case intact(Bin) of
        true -> T1;
        false -> T1#{altered := maps:get(altered, T1) + 1}
    end.

%%
%% Flooder
%%

flood_setup(Cfg) ->
    start_coord(fun(Caller) ->
                        erlang:system_monitor(self(), [busy_dist_port]),
                        Caller ! {self(), ready},
                        flood_wait_go(Cfg)
                end).

flood_go() -> ?COORD ! go, ok.

flood_result(Timeout, Path) ->
    case call_coord({result, Timeout}, Timeout + 10000) of
        {ok, Summary} -> write(Path, Summary);
        Other -> Other
    end.

flood_wait_go(Cfg) ->
    receive
        go ->
            Deadline = now_ms() + maps:get(seconds, Cfg) * 1000,
            Pool = pool(maps:get(seed, Cfg)),
            Me = self(),
            Workers = maps:from_list(
                        [begin
                             {P, _} = spawn_monitor(fun() -> flooder(Me, Py, I, Pool, Deadline) end),
                             {P, Py}
                         end || Py <- maps:get(pys, Cfg), I <- lists:seq(1, schedulers())]),
            flood_loop(Cfg, Workers, [], 0, now_ms())
    end.

flooder(_Coord, Py, I, Pool, Deadline) ->
    Tag = {flood, node(), self(), I},
    Last = flood_send({overload_slow, Py}, Tag, Pool, Deadline, 0),
    {overload_slow, Py} ! {Tag, eos, Last},
    exit({result, {Tag, Py, Last}}).

flood_send(Dest, Tag, Pool, Deadline, Seq) ->
    case Seq rem 64 =/= 0 orelse now_ms() < Deadline of
        true ->
            Dest ! {Tag, Seq + 1, pick(Pool)},
            flood_send(Dest, Tag, Pool, Deadline, Seq + 1);
        false -> Seq
    end.

flood_loop(Cfg, Workers, Sent, Busy, Start) ->
    receive
        {monitor, _, busy_dist_port, _} ->
            flood_loop(Cfg, Workers, Sent, Busy + 1, Start);
        {'DOWN', _, process, P, Why} when is_map_key(P, Workers) ->
            R = case Why of {result, X} -> X; _ -> {crashed, Why} end,
            flood_loop(Cfg, maps:remove(P, Workers), [R | Sent], Busy, Start);
        {{result, Timeout}, From, Ref} when map_size(Workers) =:= 0 ->
            Elapsed = now_ms() - Start,
            Streams = [S || S = {_, _, _} <- Sent],
            Check = check_consumers(maps:get(pys, Cfg), Streams, now_ms() + Timeout),
            From ! {Ref, {ok, #{node => node(), elapsed_ms => Elapsed, busy => Busy,
                                sent => lists:sum([L || {_, _, L} <- Streams]),
                                crashed => [C || C = {crashed, _} <- Sent],
                                check => Check}}},
            flood_loop(Cfg, Workers, Sent, Busy, Start)
    end.

%% What the slow consumers got of this node's streams, once every stream
%% has its end marker there (or Until).
check_consumers(Pys, Streams, Until) ->
    Mine = maps:from_list([{Tag, Last} || {Tag, _, Last} <- Streams]),
    Got = wait_consumers(Pys, Mine, Until),
    maps:fold(
      fun(Tag, Last, Acc) ->
              T = maps:get(Tag, Got, track_new()),
              Bad = [K || K <- [lost, dup, altered], maps:get(K, T) > 0]
                  ++ [count || maps:get(count, T) =/= Last]
                  ++ [eos || maps:get(eos, T) =/= Last],
              case Bad of
                  [] -> Acc#{ok := maps:get(ok, Acc) + 1};
                  _ -> Acc#{bad := [{Tag, maps:with([count, lost, dup, altered, eos], T), Last}
                                    | maps:get(bad, Acc)]}
              end
      end, #{ok => 0, bad => []}, Mine).

wait_consumers(Pys, Mine, Until) ->
    Got = lists:foldl(
            fun(Py, Acc) ->
                    {stress_ctl, Py} ! {slow_report, self()},
                    receive {slow_report, Py, Streams} -> maps:merge(Acc, maps:with(maps:keys(Mine), Streams))
                    after 20000 -> Acc
                    end
            end, #{}, Pys),
    Done = lists:all(fun(Tag) -> maps:get(eos, maps:get(Tag, Got, track_new())) =/= none end,
                     maps:keys(Mine)),
    case Done orelse now_ms() > Until of
        true -> Got;
        false -> timer:sleep(500), wait_consumers(Pys, Mine, Until)
    end.

%%
%% Sink
%%

sink_setup(Cfg) ->
    start_coord(fun(Caller) ->
                        Sink = spawn_link(fun() -> sink_loop(#{}) end),
                        register(overload_sink, Sink),
                        Caller ! {self(), ready},
                        sink_wait_go(Cfg, Sink)
                end).

sink_go() -> ?COORD ! go, ok.

sink_result(Timeout, Path) ->
    case call_coord({result, Timeout}, Timeout + 10000) of
        {ok, Summary} -> write(Path, Summary);
        Other -> Other
    end.

sink_loop(Streams) ->
    receive
        {report, From, Ref} ->
            From ! {Ref, Streams},
            sink_loop(Streams);
        {Tag, eos, Last} ->
            T = maps:get(Tag, Streams, track_new()),
            sink_loop(Streams#{Tag => T#{eos := Last}});
        {Tag, Seq, Bin} when is_integer(Seq) ->
            sink_loop(Streams#{Tag => track(Seq, Bin, maps:get(Tag, Streams, track_new()))});
        _ ->
            sink_loop(Streams)
    end.

sink_wait_go(Cfg, Sink) ->
    receive
        go ->
            Ms = maps:get(seconds, Cfg) * 1000,
            [{stress_ctl, Py} ! {overload_flood, self(), {overload_sink, node()}, Ms,
                                 maps:get(senders, Cfg), maps:get(seed, Cfg)}
             || Py <- maps:get(pys, Cfg)],
            sink_collect(Cfg, Sink, [])
    end.

sink_collect(Cfg, Sink, Reports) ->
    receive
        {flood_sent, Py, Streams, Stats} ->
            sink_collect(Cfg, Sink, [{Py, Streams, Stats} | Reports]);
        {{result, Timeout}, From, Ref} ->
            Until = now_ms() + Timeout,
            Reports1 = sink_reports(Reports, length(maps:get(pys, Cfg)), Until),
            Sent = maps:from_list([{Tag, Last} || {_, Ss, _} <- Reports1, {Tag, Last} <- Ss]),
            Got = sink_wait(Sink, Sent, Until),
            Check = maps:fold(
                      fun(Tag, Last, Acc) ->
                              T = maps:get(Tag, Got, track_new()),
                              Bad = [K || K <- [lost, dup, altered], maps:get(K, T) > 0]
                                  ++ [count || maps:get(count, T) =/= Last]
                                  ++ [eos || maps:get(eos, T) =/= Last],
                              case Bad of
                                  [] -> Acc#{ok := maps:get(ok, Acc) + 1};
                                  _ -> Acc#{bad := [{Tag, maps:with([count, lost, dup, altered, eos], T), Last}
                                                    | maps:get(bad, Acc)]}
                              end
                      end, #{ok => 0, bad => []}, Sent),
            From ! {Ref, {ok, #{node => node(),
                                reports => length(Reports1),
                                py_stats => [{Py, St} || {Py, _, St} <- Reports1],
                                received => lists:sum([maps:get(count, T) || T <- maps:values(Got)]),
                                check => Check}}},
            sink_collect(Cfg, Sink, Reports1)
    end.

sink_reports(Reports, N, _Until) when length(Reports) >= N -> Reports;
sink_reports(Reports, N, Until) ->
    receive {flood_sent, Py, Streams, Stats} -> sink_reports([{Py, Streams, Stats} | Reports], N, Until)
    after max(0, Until - now_ms()) -> Reports
    end.

sink_wait(Sink, Sent, Until) ->
    Ref = make_ref(),
    Sink ! {report, self(), Ref},
    Got = receive {Ref, Streams} -> Streams after 20000 -> #{} end,
    Done = lists:all(fun(Tag) -> maps:get(eos, maps:get(Tag, Got, track_new())) =/= none end,
                     maps:keys(Sent)),
    case Done orelse now_ms() > Until of
        true -> Got;
        false -> timer:sleep(500), sink_wait(Sink, Sent, Until)
    end.

%%
%% Prober: one round trip every 50 ms to stress_echo of each Pyrlang node
%%

probe_start(Pys) ->
    start_coord(fun(Caller) ->
                        Me = self(),
                        Probers = [spawn_link(fun() -> prober(Me, Py, 1, [], 0) end) || Py <- Pys],
                        Caller ! {self(), ready},
                        probe_coord(Probers)
                end).

probe_result(Path) ->
    case call_coord(result, 30000) of
        {ok, Summary} -> write(Path, Summary);
        Other -> Other
    end.

probe_coord(Probers) ->
    receive
        {result, From, Ref} ->
            [P ! {stop, self()} || P <- Probers],
            Rs = [receive {probed, P, R} -> R after 30000 -> #{timeout => P} end || P <- Probers],
            From ! {Ref, {ok, Rs}}
    end.

prober(Coord, Py, Seq, Lat, Timeouts) ->
    receive
        {stop, From} ->
            From ! {probed, self(), #{py => Py, lat => latency(Lat), timeouts => Timeouts}}
    after 50 ->
            T0 = now_us(),
            {stress_echo, Py} ! {probe, Seq},
            receive
                {probe, Seq} ->
                    L = case length(Lat) < ?LAT_SAMPLES of
                            true -> [now_us() - T0 | Lat];
                            false -> Lat
                        end,
                    prober(Coord, Py, Seq + 1, L, Timeouts)
            after 10000 ->
                    prober(Coord, Py, Seq + 1, [10000000 | Lat], Timeouts + 1)
            end
    end.

%%
%% Victim
%%

victim_setup(Cfg) ->
    start_coord(fun(Caller) -> victim_init(Cfg, Caller) end).

victim_go() -> ?COORD ! go, ok.

victim_result(Timeout, Path) ->
    case call_coord({result, Timeout}, Timeout + 10000) of
        {ok, Summary} -> write(Path, Summary);
        Other -> Other
    end.

%% Per Pyrlang node: K Python workers link to anchors here, K monitor
%% anchors here and report to the watch collector of the pytest node.
victim_init(Cfg, Caller) ->
    ok = net_kernel:monitor_nodes(true),
    Pys = maps:get(pys, Cfg),
    K = maps:get(k, Cfg),
    Infos = py_infos(Pys),
    Watch = maps:get(watch, maps:get(maps:get(watcher, Cfg), Infos)),
    Anchors = [spawn(fun() -> process_flag(trap_exit, true), anchor([]) end)
               || _ <- lists:seq(1, 2 * K)],
    {LinkAnchors, MonAnchors} = lists:split(K, Anchors),
    Watchers = lists:append(
                 [begin
                      LW = [watch_link(Py, A, Watch) || A <- LinkAnchors],
                      MW = [watch_monitor(Py, A, Watch) || A <- MonAnchors],
                      LW ++ MW
                  end || Py <- Pys]),
    case [W || {error, _} = W <- Watchers] of
        [] ->
            Caller ! {self(), ready},
            victim_wait_go(Cfg, Infos, Anchors, Watchers);
        Errors ->
            Caller ! {self(), failed, Errors}
    end.

watch_link(Py, Anchor, Watch) ->
    W = spawn(Py, stress_py, watcher, []),
    W ! {link, Anchor},
    Watch ! {expect, W, link, Anchor},
    case eventually(fun() -> lists:member(W, links_of(Anchor)) end) of
        ok -> {link, W, Anchor};
        error -> {error, {not_linked, W}}
    end.

watch_monitor(Py, Anchor, Watch) ->
    W = spawn(Py, stress_py, watcher, []),
    W ! {monitor, Anchor, Watch},
    Watch ! {expect, W, monitor, Anchor},
    case eventually(fun() -> lists:member(W, monitored_by_of(Anchor)) end) of
        ok -> {monitor, W, Anchor};
        error -> {error, {not_monitoring, W}}
    end.

eventually(Fun) -> eventually(Fun, now_ms() + 10000).
eventually(Fun, Until) ->
    case Fun() of
        true -> ok;
        false ->
            case now_ms() < Until of
                true -> timer:sleep(10), eventually(Fun, Until);
                false -> error
            end
    end.

links_of(P) ->
    case process_info(P, links) of {links, L} -> L; undefined -> [] end.

monitored_by_of(P) ->
    case process_info(P, monitored_by) of {monitored_by, L} -> L; undefined -> [] end.

%% A victim-side process that Python processes link to or monitor; it
%% traps exits and keeps what it gets.
anchor(Got) ->
    receive
        {mail, From, Ref} -> From ! {Ref, lists:reverse(Got)}, anchor(Got);
        M -> anchor([M | Got])
    end.

victim_wait_go(Cfg, Infos, Anchors, Watchers) ->
    receive
        go ->
            Deadline = now_ms() + maps:get(seconds, Cfg) * 1000,
            Pool = pool(maps:get(seed, Cfg)),
            Me = self(),
            Workers = maps:from_list(
                        [begin
                             {P, _} = spawn_monitor(fun() -> echo_worker(Me, Py, I, Pool, Deadline) end),
                             {P, Py}
                         end || Py <- maps:keys(Infos), I <- lists:seq(1, schedulers())]),
            victim_loop(#{workers => Workers, results => [], nodedown => [], start => now_ms(),
                          anchors => Anchors, watchers => Watchers})
    end.

victim_loop(St = #{workers := Workers}) ->
    receive
        {'DOWN', _, process, P, Why} when is_map_key(P, Workers) ->
            R = case Why of {result, X} -> X; _ -> #{crashed => Why} end,
            victim_loop(St#{workers := maps:remove(P, Workers),
                            results := [R | maps:get(results, St)]});
        {nodedown, N} ->
            victim_loop(St#{nodedown := [N | maps:get(nodedown, St)]});
        {nodeup, _} ->
            victim_loop(St);
        {{result, Timeout}, From, Ref} ->
            St1 = victim_wait_workers(St, now_ms() + Timeout),
            Exits = lists:append([anchor_mail(A) || A <- maps:get(anchors, St1)]),
            Rs = maps:get(results, St1),
            Sum = fun(K) -> lists:sum([maps:get(K, R, 0) || R <- Rs]) end,
            From ! {Ref, {ok, #{node => node(),
                                echo => #{sent => Sum(sent), received => Sum(received),
                                          lost => Sum(lost), dup => Sum(dup),
                                          altered => Sum(altered), timeouts => Sum(timeouts),
                                          crashed => [C || #{crashed := C} <- Rs],
                                          stuck => map_size(maps:get(workers, St1))},
                                anchor_exits => [{W, R} || {'EXIT', W, R} <- Exits],
                                anchor_other => length([M || M <- Exits, element(1, M) =/= 'EXIT']),
                                watchers => [{Kind, W} || {Kind, W, _} <- maps:get(watchers, St1)],
                                nodedown => maps:get(nodedown, St1)}}},
            victim_loop(St1)
    end.

victim_wait_workers(St = #{workers := W}, _Until) when map_size(W) =:= 0 -> St;
victim_wait_workers(St = #{workers := Workers}, Until) ->
    receive
        {'DOWN', _, process, P, Why} when is_map_key(P, Workers) ->
            R = case Why of {result, X} -> X; _ -> #{crashed => Why} end,
            victim_wait_workers(St#{workers := maps:remove(P, Workers),
                                    results := [R | maps:get(results, St)]}, Until);
        {nodedown, N} ->
            victim_wait_workers(St#{nodedown := [N | maps:get(nodedown, St)]}, Until);
        {nodeup, _} ->
            victim_wait_workers(St, Until)
    after max(0, Until - now_ms()) ->
            St
    end.

anchor_mail(A) ->
    Ref = make_ref(),
    A ! {mail, self(), Ref},
    receive {Ref, Got} -> Got after 5000 -> [] end.

%% Windowed echo through stress_echo of one Pyrlang node until Deadline;
%% stops early if the connection to it goes down (after a fault).
echo_worker(_Coord, Py, I, Pool, Deadline) ->
    monitor_node(Py, true),
    Tag = {victim, node(), self(), I},
    St = echo_loop({stress_echo, Py}, Tag, Pool, Deadline,
                   #{seq => 0, out => #{}, sent => 0, track => track_new(), timeouts => 0}),
    T = maps:get(track, St),
    exit({result, #{sent => maps:get(sent, St), received => maps:get(count, T),
                    lost => maps:get(lost, T) + map_size(maps:get(out, St)),
                    dup => maps:get(dup, T), altered => maps:get(altered, T),
                    timeouts => maps:get(timeouts, St)}}).

echo_loop(Dest = {_, Py}, Tag, Pool, Deadline, St0) ->
    St = echo_fill(Dest, Tag, Pool, Deadline, St0),
    case map_size(maps:get(out, St)) of
        0 -> St;
        _ ->
            receive
                {Tag, Seq, Bin} ->
                    echo_loop(Dest, Tag, Pool, Deadline,
                              St#{out := maps:remove(Seq, maps:get(out, St)),
                                  track := track(Seq, Bin, maps:get(track, St))});
                {nodedown, Py} ->
                    St
            after ?REPLY_TIMEOUT ->
                    St#{timeouts := 1}
            end
    end.

echo_fill(Dest, Tag, Pool, Deadline, St = #{out := Out, seq := Seq}) ->
    case map_size(Out) < ?WINDOW andalso Seq < maps:get(limit, St, infinity)
        andalso now_ms() < Deadline of
        false -> St;
        true ->
            Dest ! {Tag, Seq + 1, pick(Pool)},
            echo_fill(Dest, Tag, Pool, Deadline,
                      St#{seq := Seq + 1, out := Out#{Seq + 1 => true},
                          sent := maps:get(sent, St) + 1})
    end.

%% After a reconnect: N messages through stress_echo of each Pyrlang node
%% come back complete and in order.
exchange(Pys, N) ->
    Pool = pool(N),
    Self = self(),
    Rs = [begin
              Tag = {exchange, node(), Self, Py},
              St = echo_loop({stress_echo, Py}, Tag, Pool, now_ms() + 600000,
                             #{seq => 0, out => #{}, sent => 0, track => track_new(),
                               timeouts => 0, limit => N}),
              {Py, St}
          end || Py <- Pys],
    Bad = [{Py, maps:get(track, St), maps:get(timeouts, St)}
           || {Py, St} <- Rs,
              maps:get(count, maps:get(track, St)) =/= N
                  orelse maps:get(lost, maps:get(track, St)) > 0
                  orelse maps:get(dup, maps:get(track, St)) > 0
                  orelse maps:get(altered, maps:get(track, St)) > 0],
    case Bad of
        [] -> ok;
        _ -> {error, Bad}
    end.

%% The restarted victim: spawns many catchers (processes that leave what
%% they get in their queues) so that pids of the old incarnation have live namesakes here,
%% and tells the watch collector about some of them.
reborn(Cfg) ->
    start_coord(fun(Caller) ->
                        Infos = py_infos(maps:get(pys, Cfg)),
                        Watch = maps:get(watch, maps:get(maps:get(watcher, Cfg), Infos)),
                        Catchers = [spawn(fun() -> receive stop_catcher -> ok end end)
                                    || _ <- lists:seq(1, maps:get(catchers, Cfg))],
                        Watch ! {reborn, node(), lists:sublist(Catchers, 64)},
                        Caller ! {self(), ready},
                        reborn_loop(Catchers)
                end).

%% Old pids came back from the collector ({old_pids, Pids}); fresh and
%% stale messages were sent. Did any process here get a stale one?
reborn_check(Timeout) ->
    call_coord(check, Timeout).

reborn_loop(Catchers) ->
    receive
        {old_pids, Old} ->
            put(old, Old),
            reborn_loop(Catchers);
        {check, From, Ref} ->
            Old = case get(old) of undefined -> []; O -> O end,
            Live = sets:from_list([pid_numbers(P) || P <- processes()]),
            Namesakes = length([P || P <- Old, sets:is_element(pid_numbers(P), Live)]),
            Stale = [M || P <- processes(),
                          {messages, Ms} <- [process_info(P, messages)],
                          M <- Ms, element(1, M) =:= stale],
            Fresh = length([M || P <- Catchers,
                                 {messages, Ms} <- [process_info(P, messages)],
                                 M <- Ms, element(1, M) =:= fresh]),
            From ! {Ref, #{old => length(Old), namesakes => Namesakes,
                           stale => length(Stale), fresh => Fresh}},
            reborn_loop(Catchers)
    end.

%% A pid's number and serial, whatever its creation (NEW_PID_EXT).
pid_numbers(P) ->
    B = term_to_binary(P),
    <<_:(byte_size(B) - 12)/binary, Num:32, Ser:32, _Creation:32>> = B,
    {Num, Ser}.
