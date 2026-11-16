%% A batch of Python calls built in Erlang and run on a Python node in one
%% round trip.
%%
%% 1. python examples/e02_registered_process.py   (any Pyrlang node will do)
%% 2. erlc -o examples py.erl/py.erl examples/e07_notebook_batch.erl
%% 3. erl -noshell -pa examples -name erl@127.0.0.1 -setcookie COOKIE \
%%        -s e07_notebook_batch

-module(e07_notebook_batch).

-export([start/0, start/1]).

start() -> start(['py@127.0.0.1']).

%% `erl -s e07_notebook_batch start Node` passes the node name in a list.
start([Node]) ->
    %% Build the batch; nothing is sent yet. Each call gives a reference
    %% to its future result for use in later calls.
    S0 = py:batch_new(),
    {S1, R1} = py:batch_call(S0, [<<"datetime">>, "datetime", now], []),
    {S2, R2} = py:batch_call(S1, [datetime, datetime, <<"now">>], [], #{}),
    {S3, Diff} = py:batch_call(S2, [R2, '__sub__'], [R1], #{}),
    {S4, _R4} = py:batch_call(S3, [Diff, <<"total_seconds">>], []),

    Ctx = py:new_context(Node),

    %% Run it: the result of the last call comes back (immediate => true
    %% is the default for batches).
    Result = py:batch_run(Ctx, S4),
    io:format("Result1 (immediate) = ~p~n", [Result]),

    %% Run it again, keep the result on the Python node, fetch it later.
    Result2Ref = py:batch_run(Ctx, S4, #{immediate => false}),
    Result2 = py:retrieve(Ctx, Result2Ref),
    io:format("Result2 (retrieved) = ~p~n", [Result2]),

    py:destroy(Ctx),
    io:format("Finished~n"),
    init:stop().
