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

%% File    : luerl_ccalls_tests.erl
%% Purpose : How deep Erlang functions and Lua code may call each other.

-module(luerl_ccalls_tests).

-include_lib("eunit/include/eunit.hrl").

do(Code) ->
    {ok,Res,_} = luerl:do(Code, luerl:init()),
    Res.

%% Lua code which calls itself through pcall is nested one deeper for
%% each call. Some of that is fine.
nested_pcall_test() ->
    ?assertEqual([100],
                 do(<<"local function down(n)\n"
                      "  if n == 0 then return 0 end\n"
                      "  local ok, v = pcall(down, n - 1)\n"
                      "  return v + 1\n"
                      "end\n"
                      "return down(100)">>)).

%% Too much of it is an error which pcall catches, and the state is
%% as good as before: the same call can be made again.
too_deep_test() ->
    ?assertEqual([false,<<"C stack overflow">>,false,<<"C stack overflow">>,10],
                 do(<<"local function down(n)\n"
                      "  if n == 0 then return 0 end\n"
                      "  local ok, v = pcall(down, n - 1)\n"
                      "  if not ok then error(v, 0) end\n"
                      "  return v + 1\n"
                      "end\n"
                      "local ok1, e1 = pcall(down, 1000)\n"
                      "local ok2, e2 = pcall(down, 1000)\n"
                      "return ok1, e1, ok2, e2, down(10)">>)).

%% A library function as its own metamethod never runs an instruction.
%% These used to end when the memory did.
own_metamethod_test_() ->
    [{Name,
      ?_assertMatch([false,<<"C stack overflow">>],
                    do(<<"local t = setmetatable({}, {", Meta/binary, "})\n",
                         "local ok, e = pcall(", Call/binary, ", t)\n"
                         "return ok, e">>))} ||
        {Name,Meta,Call} <-
            [{"__tostring = tostring",<<"__tostring = tostring">>,<<"tostring">>},
             {"__pairs = pairs",<<"__pairs = pairs">>,<<"pairs">>}]].

%% With pcall as the metamethod each level catches the error of the
%% one below it, so the call returns.
call_is_pcall_test() ->
    ?assertEqual([true],
                 do(<<"local t = setmetatable({}, {__call = pcall})\n"
                      "return (t())">>)).

%% The same from the interface, and the state which comes back can be
%% used again.
too_deep_from_erlang_test() ->
    St0 = luerl:init(),
    {ok,_,St1} = luerl:do(<<"t = setmetatable({}, {__tostring = tostring})\n"
                            "function f() return tostring(t) end">>, St0),
    {lua_error,c_stack_overflow,St2} = luerl:call_function([<<"f">>], [], St1),
    {lua_error,c_stack_overflow,St3} = luerl:call_function([<<"f">>], [], St2),
    ?assertMatch({ok,[2],_}, luerl:do(<<"return 1 + 1">>, St3)).
