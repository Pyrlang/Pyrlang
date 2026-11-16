%% Notebook-style calls from Erlang to Python: results stay on the Python
%% node and are used as arguments of later calls.
%%
%% 1. python examples/e02_registered_process.py   (any Pyrlang node will do)
%% 2. erlc -o examples py.erl/py.erl examples/e06_notebook_calls.erl
%% 3. erl -noshell -pa examples -name erl@127.0.0.1 -setcookie COOKIE \
%%        -s e06_notebook_calls

-module(e06_notebook_calls).

-export([start/0, start/1]).

start() -> start(['py@127.0.0.1']).

%% `erl -s e06_notebook_calls start Node` passes the node name in a list.
start([Node]) ->
    %% A notebook (context) on the Python node keeps the results.
    Ctx = py:new_context(Node),

    %% datetime.datetime.now(). The first path element is the module to
    %% import; binaries, strings and atoms all work as names.
    DT1 = py:call(Ctx, [<<"datetime">>, "datetime", now], []),
    timer:sleep(100),
    %% The same with keyword arguments, here none.
    DT2 = py:call(Ctx, [datetime, datetime, <<"now">>], [], #{}),

    %% DT2 - DT1: the two results never left Python.
    Diff = py:call(Ctx, [DT2, '__sub__'], [DT1], #{}),

    %% Diff.total_seconds(), returned at once and not stored.
    Result1 = py:call(Ctx, [Diff, <<"total_seconds">>], [], #{},
                      #{immediate => true}),
    io:format("Result1 (immediate) = ~p~n", [Result1]),

    %% Or store it on the Python node and fetch it later.
    Result2Ref = py:call(Ctx, [Diff, <<"total_seconds">>], []),
    Result2 = py:retrieve(Ctx, Result2Ref),
    io:format("Result2 (retrieved) = ~p~n", [Result2]),

    %% Drop the notebook and everything it holds.
    py:destroy(Ctx),
    io:format("Finished~n"),
    init:stop().
