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

%% File    : luerl_max_string_tests.erl
%% Purpose : Tests for the string size limit.

-module(luerl_max_string_tests).

-include_lib("eunit/include/eunit.hrl").

limited(Max) -> luerl:set_max_string(Max, luerl:init()).

default_is_no_limit_test() ->
    ?assertEqual(infinity, luerl:get_max_string(luerl:init())),
    ?assertMatch({ok,[2000],_},
		 luerl:do(<<"return #string.rep('x', 2000)">>, luerl:init())).

set_get_test() ->
    ?assertEqual(1000, luerl:get_max_string(limited(1000))),
    ?assertEqual(infinity, luerl:get_max_string(limited(infinity))).

%% Every way of building one: just under the limit is fine, over it is an error.
builders_test_() ->
    [ ?_assertMatch({{ok,[1000],_},{lua_error,string_too_large,_}},
		    {run(Under),run(Over)})
      || {Under,Over} <-
	     [{"string.rep('x', 1000)", "string.rep('x', 1001)"},
	      {"string.rep('x', 334, '--')", "string.rep('x', 335, '--')"},
	      {"string.rep('x', 500) .. string.rep('y', 500)",
	       "string.rep('x', 500) .. string.rep('y', 501)"},
	      {"table.concat({string.rep('x', 499), string.rep('y', 499)}, '--')",
	       "table.concat({string.rep('x', 500), string.rep('y', 499)}, '--')"},
	      {"string.format('%1000d', 1)", "string.format('%1001d', 1)"},
	      {"string.format('%s%s', string.rep('x', 500), string.rep('y', 500))",
	       "string.format('%s%s', string.rep('x', 501), string.rep('y', 500))"},
	      {"string.gsub(string.rep('x', 10), 'x', string.rep('y', 100))",
	       "string.gsub(string.rep('x', 10), 'x', string.rep('y', 101))"}] ].

run(Expr) ->
    Src = ["local s = ", Expr, "; return #s"],
    luerl:do(iolist_to_binary(Src), limited(1000)).

%% The size is checked first: nothing this long is ever allocated.
checked_before_building_test() ->
    Src = <<"local x = 'x'; for i = 1, 60 do x = x .. x end; return #x">>,
    {Us,R} = timer:tc(fun () -> luerl:do(Src, limited(1 bsl 20)) end),
    ?assertMatch({lua_error,string_too_large,_}, R),
    ?assert(Us < 1000000).

%% An ordinary error: a script may catch it and go on.
pcall_catches_test() ->
    ?assertMatch({ok,[false,7],_},
		 luerl:do(<<"local ok = pcall(string.rep, 'x', 1001); return ok, 7">>,
			  limited(1000))).

%% No bytes, so no limit stops it: any number of empty strings is the
%% empty string, and is not built out of that many pieces.
rep_of_nothing_test() ->
    Src = <<"return string.rep('', 1e15), string.rep('', 1e15, ''), "
	    "string.rep('', 0), string.rep('x', 0, '')">>,
    {Us,R} = timer:tc(fun () -> luerl:do(Src, luerl:init()) end),
    ?assertMatch({ok,[<<>>,<<>>,<<>>,<<>>],_}, R),
    ?assert(Us < 1000000).

%% string.pack keeps to the limit too: the padding of a fixed-size
%% string is checked before it is made, the whole of it before it is
%% joined.
pack_test_() ->
    [?_assertMatch({ok,[1000],_}, run("string.pack('c1000', 'x')")),
     ?_assertMatch({lua_error,string_too_large,_},
		   run("string.pack('c1001', 'x')")),
     ?_assertMatch({ok,[1000],_}, run("string.pack(string.rep('x', 1000))")),
     ?_assertMatch({lua_error,string_too_large,_},
		   run("string.pack(string.rep('x', 1001))")),
     ?_assertMatch({ok,[false,<<"string_too_large!">>],_},
		   luerl:do(<<"return pcall(string.pack, 'c1001', 'x')">>,
			    limited(1000))),
     {"nine gigabytes of padding",
      fun () ->
	      {Us,R} = timer:tc(fun () -> run("string.pack('c9999999999', '')") end),
	      ?assertMatch({lua_error,string_too_large,_}, R),
	      ?assert(Us < 1000000)
      end},
     ?_assertMatch({ok,[100000],_},
		   luerl:do(<<"return #string.pack('c100000', 'x')">>,
			    luerl:init()))].
