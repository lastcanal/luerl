%% Copyright (c) 2026 Robert Virding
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

%% File    : luerl_sandbox_tests.erl
%% Purpose : The sandbox and its limits: fuel, time and reductions.

-module(luerl_sandbox_tests).

-include_lib("eunit/include/eunit.hrl").

-define(LOOP, "n = 0; while true do n = n + 1 end").

run_test() ->
    ?assertMatch({ok,[3],_}, luerl_sandbox:run("return 1 + 2")),
    ?assertMatch({ok,[3],_}, luerl_sandbox:run("return 1 + 2", luerl_sandbox:init())),
    ?assertMatch({ok,[3],_}, luerl_sandbox:run("return 1 + 2", #{}, luerl_sandbox:init())).

sandboxed_test() ->
    ?assertMatch({lua_error,_,_}, luerl_sandbox:run("return os.getenv('HOME')")).

%% A run which is given no limits has the default fuel.
default_fuel_test() ->
    {ok,_,St1} = luerl_sandbox:run("return 1", luerl_sandbox:init()),
    Left1 = luerl:get_fuel(St1),
    ?assert(Left1 < 1000000),
    ?assert(Left1 > 999000),
    {ok,_,St2} = luerl_sandbox:run("return 1", #{spawn_opts => []}, luerl_sandbox:init()),
    ?assertEqual(Left1, luerl:get_fuel(St2)).

%% It stops a loop, unless the machine is so slow that the default
%% time does first.
default_limits_test() ->
    case luerl_sandbox:run(?LOOP, luerl_sandbox:init()) of
        {lua_error,out_of_fuel,St} -> ?assertEqual(0, luerl:get_fuel(St));
        {error,timeout} -> ok
    end.

%% A run which is given a limit of its own gets no fuel it did not ask
%% for, so it ends as it did before there was fuel.
own_limit_test() ->
    St = luerl_sandbox:init(),
    {ok,_,St1} = luerl_sandbox:run("return 1", #{max_time => 1000}, St),
    ?assertEqual(infinity, luerl:get_fuel(St1)),
    {ok,_,St2} = luerl_sandbox:run("return 1", [{max_reductions,none}], St),
    ?assertEqual(infinity, luerl:get_fuel(St2)),
    %% Two million instructions and more.
    Long = "local s = 0; for i = 1, 300000 do s = s + i end; return s",
    ?assertMatch({ok,[_],_}, luerl_sandbox:run(Long, #{max_time => 60000}, St)),
    ?assertEqual({error,timeout}, luerl_sandbox:run(?LOOP, #{max_time => 50}, St)).

%% Fuel stops a loop long before its time is up. The state comes back.
fuel_test() ->
    {T,Reply} = timer:tc(fun () ->
                                 luerl_sandbox:run(?LOOP, #{max_fuel => 100000,max_time => 60000},
                                                   luerl_sandbox:init())
                         end),
    ?assertMatch({lua_error,out_of_fuel,_}, Reply),
    ?assert(T < 30000000),
    {lua_error,out_of_fuel,St} = Reply,
    ?assertEqual(0, luerl:get_fuel(St)).

%% What the code did before it was stopped is in the state, and the
%% state can be run again: each run gets its fuel anew.
state_survives_test() ->
    {lua_error,out_of_fuel,St1} =
        luerl_sandbox:run(?LOOP, #{max_fuel => 10000}, luerl_sandbox:init()),
    {ok,[N],St2} = luerl_sandbox:run("return n", St1),
    %% A turn of the loop is ten instructions.
    ?assert(N > 100),
    ?assert(N < 10000),
    %% The run of "return n" had the default fuel and used a little.
    Left = luerl:get_fuel(St2),
    ?assert(Left < 1000000),
    ?assert(Left > 999000),
    %% And one which is given fuel has all of it.
    {ok,_,St3} = luerl_sandbox:run("return n", #{max_fuel => 500}, St2),
    ?assert(luerl:get_fuel(St3) > 400).

%% The same run stops at the same place every time.
exact_test() ->
    Run = fun () ->
                  {lua_error,out_of_fuel,St1} =
                      luerl_sandbox:run(?LOOP, [{max_fuel,5000}], luerl_sandbox:init()),
                  {ok,[N],_} = luerl_sandbox:run("return n", St1),
                  N
          end,
    N = Run(),
    ?assertEqual([N,N,N], [Run(),Run(),Run()]).

enough_fuel_test() ->
    Code = "local s = 0; for i = 1, 1000 do s = s + i end; return s",
    ?assertMatch({ok,[500500],_}, luerl_sandbox:run(Code, #{max_fuel => 100000}, luerl:init())),
    ?assertMatch({lua_error,out_of_fuel,_}, luerl_sandbox:run(Code, #{max_fuel => 100}, luerl:init())).

%% With none the fuel of the state is left alone: no limit, or the
%% caller's own.
no_fuel_test() ->
    St = luerl_sandbox:init(),
    ?assertEqual({error,timeout},
                 luerl_sandbox:run(?LOOP, #{max_fuel => none,max_time => 50}, St)),
    {ok,_,St1} = luerl_sandbox:run("return 1", #{max_fuel => none}, St),
    ?assertEqual(infinity, luerl:get_fuel(St1)),
    ?assertMatch({lua_error,out_of_fuel,_},
                 luerl_sandbox:run(?LOOP, #{max_fuel => none,max_time => 60000},
                                   luerl:set_fuel(5000, St))).

bad_fuel_test() ->
    ?assertExit(badarg, luerl_sandbox:run("return 1", #{max_fuel => -1}, luerl:init())),
    ?assertExit(badarg, luerl_sandbox:run("return 1", #{max_fuel => lots}, luerl:init())).

%% Time and reductions still stop what fuel does not count, the work
%% inside a library function. They kill the process: no state.
time_test() ->
    ?assertEqual({error,timeout},
                 luerl_sandbox:run("return string.rep('x', 100000000):rep(100)",
                                   #{max_time => 20}, luerl_sandbox:init())).

reductions_test() ->
    ?assertMatch({error,{reductions,_}},
                 luerl_sandbox:run(?LOOP, #{max_reductions => 100,max_fuel => none,
                                           max_time => 60000},
                                   luerl_sandbox:init())).

%% The old interface has no fuel and does what it did.
old_interface_test() ->
    St = luerl_sandbox:init(),
    ?assertMatch({ok,[3],_}, luerl_sandbox:run("return 1 + 2", St, 0)),
    ?assertEqual({error,timeout}, luerl_sandbox:run(?LOOP, St, 0, [], 50)),
    ?assertMatch({error,{reductions,_}}, luerl_sandbox:run(?LOOP, St, 100, [], 60000)).
