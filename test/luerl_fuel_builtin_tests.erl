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

%% File    : luerl_fuel_builtin_tests.erl
%% Purpose : Tests for the fuel library functions pay for their work,
%%           and for the pattern matcher step limit.

-module(luerl_fuel_builtin_tests).

-include_lib("eunit/include/eunit.hrl").

-define(FUEL, 5000000).

%% run(Source [, State]) -> {Result,Microseconds}.
%% used(Source [, State]) -> Fuel.
%%  Run with a budget of ?FUEL, or in the state given.

fuelled() -> luerl:set_fuel(?FUEL, luerl:init()).

run(Src) -> run(Src, fuelled()).

run(Src, St) ->
    {Us,Res} = timer:tc(fun () -> luerl:do(iolist_to_binary(Src), St) end),
    {Res,Us}.

used(Src) -> used(Src, fuelled()).

used(Src, St0) ->
    {ok,_,St1} = luerl:do(iolist_to_binary(Src), St0),
    luerl:get_fuel(St0) - luerl:get_fuel(St1).

%% One instruction each, and each used to run for as long as its
%% arguments said. Now they stop when the fuel does, the state says
%% there is none left, and they have not been at it for long.

-define(SLOW_PATTERN, "string.rep('a', 800), '.-.-.-b'").

hazards() ->
    [{"find", "return string.find(" ?SLOW_PATTERN ")"},
     {"match", "return string.match(" ?SLOW_PATTERN ")"},
     {"gmatch", "return string.gmatch(" ?SLOW_PATTERN ")"},
     {"gsub", "return string.gsub(" ?SLOW_PATTERN ", '')"},
     {"unpack", "return table.unpack({}, 1, 1e8)"},
     {"unpack 5.1", "return unpack({}, 1, 1e8)"},
     {"byte", "return string.byte(string.rep('a', 6000000), 1, -1)"},
     {"codepoint", "return utf8.codepoint(string.rep('a', 6000000), 1, -1)"},
     {"concat", "return table.concat({'a','b'}, ',', 1, 1e9)"},
     {"sort a big array",
      "local t = {} for i = 1, 400000 do t[i] = (i * 7919) % 100003 end "
      "table.sort(t)"},
     {"sort a sparse array", "local t = {3,2,1} t[1e9] = 0 table.sort(t)"},
     {"next over a hole", "local t = {} t[1e9] = 0 return next(t)"},
     {"pairs over a hole",
      "local t = {} t[1e9] = 0 for k, v in pairs(t) do return k end"},
     {"load", "return load(string.rep('local x = 1\\n', 45000))"},
     {"loadstring", "return loadstring(string.rep('local x = 1\\n', 45000))"},
     {"pack", "return string.pack(string.rep('x', 6000000))"},
     {"packsize", "return string.packsize(string.rep('x', 6000000))"},
     {"string.unpack",
      "return string.unpack(string.rep('b', 6000000), string.rep('a', 6000000))"}].

hazards_stop_test_() ->
    [ {Name,{timeout,60,fun () -> stops(Src) end}} || {Name,Src} <- hazards() ].

stops(Src) ->
    {Res,Us} = run(Src),
    ?assertMatch({lua_error,out_of_fuel,_}, Res),
    {lua_error,out_of_fuel,St} = Res,
    ?assertEqual(0, luerl:get_fuel(St)),
    ?assert(Us < 1000000).

%% The same through pcall: out of fuel is not an error a script catches.

hazards_stop_in_pcall_test_() ->
    [ {Name,{timeout,60,
	     fun () ->
		     Src1 = ["return pcall(function () ",Src," end)"],
		     ?assertMatch({{lua_error,out_of_fuel,_},_}, run(Src1))
	     end}} || {Name,Src} <- hazards() ].

%% A pattern that needs many steps but no more than there is fuel for
%% runs to its end.

pattern_within_fuel_test() ->
    Src = "return string.find(string.rep('a', 60), '.-.-.-b')",
    ?assertMatch({{ok,[nil],_},_}, run(Src)),
    ?assert(used(Src) > 30000).

%% What each costs. Both scripts of a pair run the same instructions,
%% so the difference is what the function took for its work.

costs_test_() ->
    T = "local t, u = {}, {} for i = 1, 100 do t[i] = 'x' end ",
    S = "local s, e = string.rep('a', 100), '' ",
    [ {Name,?_assertEqual(Units, used(More) - used(Less))}
      || {Name,Units,More,Less} <-
	     [%% One for each value.
	      {"unpack i j", 100, [T,"return table.unpack(t, 1, 100)"],
	       [T,"return table.unpack(t, 1, 0)"]},
	      {"unpack", 100, [T,"return table.unpack(t)"],
	       [T,"return table.unpack(u)"]},
	      {"unpack of nothing", 1000, "return table.unpack({}, 1, 1000)",
	       "return table.unpack({}, 1, 0)"},
	      {"byte i j", 100, [S,"return string.byte(s, 1, 100)"],
	       [S,"return string.byte(s, 1, 0)"]},
	      {"byte to the end", 100, [S,"return string.byte(s, 1, -1)"],
	       [S,"return string.byte(e, 1, -1)"]},
	      {"byte", 1, [S,"return string.byte(s)"],
	       [S,"return string.byte(e)"]},
	      {"codepoint", 99, [S,"return utf8.codepoint(s, 1, 100)"],
	       [S,"return utf8.codepoint(s, 1, 1)"]},
	      %% One for each element joined.
	      {"concat i j", 100, [T,"return table.concat(t, '', 1, 100)"],
	       [T,"return table.concat(t, '', 1, 0)"]},
	      {"concat", 100, [T,"return table.concat(t)"],
	       [T,"return table.concat(u)"]},
	      %% One for each byte of the format.
	      {"string.unpack", 100,
	       [S,"return string.unpack(string.rep('b', 100), s)"],
	       [S,"return string.unpack(string.rep('b', 0), s)"]},
	      {"pack", 100, [S,"return string.pack(string.rep('x', 100), s)"],
	       [S,"return string.pack(string.rep('x', 0), s)"]},
	      {"packsize", 100, "return string.packsize(string.rep('x', 100))",
	       "return string.packsize(string.rep('x', 0))"},
	      %% One for each try of a pattern item at a position: 'b'
	      %% at each of the 100, and at the end.
	      {"find", 101, [S,"return string.find(s, 'b', 1, false)"],
	       [S,"return string.find(s, 'b', 1, true)"]},
	      {"match", 101, [S,"return string.match(s, 'b', 1)"],
	       [S,"return string.match(e, 'b', 2)"]},
	      {"gmatch", 100, [S,"return string.gmatch(s, 'b')"],
	       [S,"return string.gmatch(e, 'b')"]},
	      {"gsub", 100, [S,"return string.gsub(s, 'b', '')"],
	       [S,"return string.gsub(e, 'b', '')"]},
	      %% Anchored: '^' and 'b' where it starts and nowhere else.
	      {"find anchored", 2, [S,"return string.find(s, '^b', 1, false)"],
	       [S,"return string.find(s, '^b', 1, true)"]},
	      {"gsub anchored", 2 - 1, [S,"return string.gsub(s, '^b', '')"],
	       [S,"return string.gsub(e, 'b', '')"]},
	      %% One for each empty slot next steps over: 2 to 1000.
	      {"next", 999, "local t = {1} t[1001] = 2 return next(t, 1)",
	       "local t = {1} t[2] = 2 return next(t, 1)"},
	      %% Each slot of the array, 0 to 100, and the 99 comparisons
	      %% it takes to see that a hundred equal elements are sorted.
	      {"sort", 101 + 99, [T,"table.sort(t)"], [T,"table.sort(u)"]},
	      %% 32 for each byte of source.
	      {"load", 32 * 100,
	       "return load(string.rep(' ', 100) .. 'return 1')",
	       "return load(string.rep(' ', 0) .. 'return 1')"},
	      {"loadstring", 32 * 100,
	       "return loadstring(string.rep(' ', 100) .. 'return 1')",
	       "return loadstring(string.rep(' ', 0) .. 'return 1')"}] ].

%% Sorting N elements takes at least N-1 comparisons and never more
%% than N * log2(N).

sort_comparisons_test() ->
    Fill = fun (N) ->
		   ["local t = {} for i = 1, ",integer_to_list(N),
		    " do t[i] = (i * 7919) % 1009 end "]
	   end,
    Sort = used([Fill(1000),"table.sort(t)"]) - used(Fill(1000)),
    ?assert(Sort >= 1001 + 999),
    ?assert(Sort =< 1001 + 10000 + 10),
    %% A comparison function runs its own instructions on top of that.
    Func = used([Fill(1000),"table.sort(t, function (a, b) return a < b end)"])
	- used(Fill(1000)),
    ?assert(Func > Sort).

%% The same call takes the same fuel every time.

same_every_time_test_() ->
    [ {Name,fun () -> ?assertEqual(used(Src), used(Src)) end}
      || {Name,Src} <- works() ].

%% And the answers are what they are without a budget.

same_as_unlimited_test_() ->
    [ {Name,fun () ->
		    {ok,Limited,_} = luerl:do(iolist_to_binary(Src), fuelled()),
		    {ok,Unlimited,St} = luerl:do(iolist_to_binary(Src), luerl:init()),
		    ?assertEqual(Unlimited, Limited),
		    ?assertEqual(infinity, luerl:get_fuel(St))
	    end} || {Name,Src} <- works() ].

works() ->
    Text = "local s = string.rep('The quick brown fox, 12 times. ', 50) ",
    [{"find", [Text,"return s:find('(%d+) (%a+)')"]},
     {"find at init", [Text,"return s:find('%a+', 40)"]},
     {"find anchored", [Text,"return s:find('^%a+'), s:find('^%a+', 5), s:find('^%d')"]},
     {"gsub anchored", [Text,"return s:gsub('^%a+', '-'), ('aaa'):gsub('^a', '-')"]},
     {"gmatch anchored", "local n = 0 for w in ('aaa'):gmatch('^a') do n = n + 1 end return n"},
     {"find plain", [Text,"return s:find('fox', 1, true)"]},
     {"find nothing", [Text,"return s:find('%d%d%d')"]},
     {"match", [Text,"return s:match('^(%a+) (%a+)')"]},
     {"match backreference", "return ('abcabc'):match('(abc)%1')"},
     {"match frontier", "return ('THE (quick) fox'):find('%f[%a]%a+%f[%A]')"},
     {"match balanced", "return ('f(a(b)c) d'):match('%b()')"},
     {"gmatch",
      [Text,"local n = 0 for w in s:gmatch('%a+') do n = n + #w end return n"]},
     {"gsub string", [Text,"return s:gsub('(%a+)', '<%1>')"]},
     {"gsub function", [Text,"return s:gsub('%d+', function (d) return d * 2 end)"]},
     {"gsub table", [Text,"return s:gsub('%a+', {quick = 'slow'}, 7)"]},
     {"gsub empty matches", "return ('abc'):gsub('x*', '-')"},
     {"byte", [Text,"return s:byte(1, 40)"]},
     {"codepoint", "return utf8.codepoint('h\\195\\169llo', 1, -1)"},
     {"unpack", "return table.unpack({1, 2, 3, nil, 5}, 1, 5)"},
     {"unpack below one", "local t = {1} t[0] = 0 t[-1] = -1 return table.unpack(t, -1, 2)"},
     {"concat", "return table.concat({1, 2, 'x', 4.5}, ', ', 2, 4)"},
     {"sort",
      "local t = {} for i = 1, 200 do t[i] = (i * 7919) % 211 end "
      "table.sort(t) return table.concat(t, ' ')"},
     {"sort function",
      "local t = {} for i = 1, 200 do t[i] = (i * 7919) % 211 end "
      "table.sort(t, function (a, b) return a > b end) return table.concat(t, ' ')"},
     {"pairs over holes",
      "local t = {1, 2} t[50] = 3 t.x = 4 local n = 0 "
      "for k, v in pairs(t) do n = n + v end return n"},
     {"load", "return load('return 1 + 1')()"},
     {"pack and unpack", "return string.unpack('<i4 z', string.pack('<i4 z', 7, 'x'))"},
     {"packsize", "return string.packsize('<i4 i8')"}].

%% The pattern matcher step limit.

limited(Steps) -> luerl:set_max_match_steps(Steps, luerl:init()).

max_match_steps_default_test() ->
    ?assertEqual(infinity, luerl:get_max_match_steps(luerl:init())),
    ?assertEqual(1000, luerl:get_max_match_steps(limited(1000))),
    ?assertEqual(infinity, luerl:get_max_match_steps(limited(infinity))).

%% Over the limit is the error Lua has for it, and pcall catches it.

too_complex_test_() ->
    [ {Name,{timeout,60,
	     fun () ->
		     Src1 = ["return pcall(function () ",Src," end)"],
		     {Res,Us} = run(Src1, limited(2000000)),
		     ?assertMatch({ok,[false,<<"pattern too complex">>],_}, Res),
		     ?assert(Us < 5000000),
		     ?assertMatch({{lua_error,pattern_too_complex,_},_},
				  run(Src, limited(2000000)))
	     end}}
      || {Name,Src} <- lists:sublist(hazards(), 4) ].

%% The limit is for one call: the 101 steps of this find fit, as often
%% as it is called, and one step less does not.

limit_is_per_call_test() ->
    Src = "local s, n = string.rep('a', 100), 0 "
	"for i = 1, 50 do if not s:find('b') then n = n + 1 end end return n",
    ?assertMatch({{ok,[50],_},_}, run(Src, limited(101))),
    ?assertMatch({{lua_error,pattern_too_complex,_},_}, run(Src, limited(100))).

%% Limit and budget together: the smaller one stops the matcher, and
%% when it is the fuel there is nothing to catch.

limit_and_fuel_test() ->
    Src = "return pcall(string.find, " ?SLOW_PATTERN ")",
    Both = fun (Steps, Fuel) ->
		   luerl:set_fuel(Fuel, limited(Steps))
	   end,
    ?assertMatch({{ok,[false,<<"pattern too complex">>],_},_},
		 run(Src, Both(10000, ?FUEL))),
    ?assertMatch({{lua_error,out_of_fuel,_},_}, run(Src, Both(?FUEL, 10000))),
    ?assertMatch({{lua_error,out_of_fuel,_},_}, run(Src, Both(10000, 10000))).

%% None of it comes back through pcall. The steps of a pattern that
%% was too complex are spent ...

too_complex_is_paid_for_test() ->
    St = luerl:set_fuel(?FUEL, limited(10000)),
    Once = "pcall(string.find, " ?SLOW_PATTERN ")",
    ?assert(used(Once, St) >= 10000),
    ?assert(used([Once," ",Once," ",Once], St) >= 30000),
    %% ... so a script cannot go on doing it.
    {Res,Us} = run(["while true do ",Once," end"], St),
    ?assertMatch({lua_error,out_of_fuel,_}, Res),
    ?assert(Us < 5000000).

%% And so is the work before any other error.

errors_are_paid_for_test_() ->
    T = "local t = {} for i = 1, 1000 do t[i] = 'x' end t[1001] = {} ",
    S = "local s = string.rep('a', 1000) ",
    [ {Name,fun () ->
		    {ok,[false|_],_} = luerl:do(iolist_to_binary(Fails), fuelled()),
		    ?assert(used(Fails) - used(Base) >= Units)
	    end}
      || {Name,Units,Fails,Base} <-
	     [{"concat of a table", 1001,
	       [T,"return pcall(table.concat, t)"], [T,"return pcall(type, t)"]},
	      {"concat past the end", 5000,
	       [T,"return pcall(table.concat, t, '', 1, 5000)"],
	       [T,"return pcall(type, t)"]},
	      {"sort of a table", 1001,
	       [T,"return pcall(table.sort, t)"], [T,"return pcall(type, t)"]},
	      {"codepoint of no UTF-8", 1001,
	       [S,"return pcall(utf8.codepoint, s .. '\\255', 1, -1)"],
	       [S,"return pcall(type, s .. '\\255')"]},
	      {"unpack of a bad format", 1001,
	       [S,"return pcall(string.unpack, string.rep('b', 1000) .. '?', s)"],
	       [S,"return pcall(type, string.rep('b', 1000) .. '?')"]},
	      {"pack of a bad format", 1001,
	       [S,"return pcall(string.pack, string.rep('x', 1000) .. '?')"],
	       [S,"return pcall(type, string.rep('x', 1000) .. '?')"]},
	      %% The capture is still open where %1 wants it, which the
	      %% matcher only finds out after a thousand steps.
	      {"find with a bad backreference", 1000,
	       [S,"return pcall(string.find, s .. 'b', '(.-b%1)')"],
	       [S,"return pcall(type, s .. 'b')"]},
	      {"gsub with a failing function", 1000,
	       [S,"return pcall(string.gsub, s, 'a', function () error('no') end)"],
	       [S,"return pcall(type, s)"]},
	      {"gsub with a bad replacement", 1000,
	       [S,"return pcall(string.gsub, s, 'a', '%2')"],
	       [S,"return pcall(type, s)"]}] ].

%% An error in gsub after the replacement function has run leaves what
%% the function did, its fuel and its assignments.

gsub_error_keeps_state_test() ->
    Src = "local n = 0 "
	"local function f(c) "
	"  n = n + 1 "
	"  if n < 10 then for i = 1, 1000 do end return c end "
	"  return {} "				%Not a replacement
	"end "
	"local ok, err = pcall(string.gsub, string.rep('a', 20), 'a', f) "
	"return ok, err, n",
    {Res,_} = run(Src),
    ?assertMatch({ok,[false,<<"invalid replacement value (a table)">>,10],_}, Res),
    ?assert(used(Src) > 9 * 1000).

%% It is all in the state that comes back with out_of_fuel.

state_after_out_of_fuel_test() ->
    {{lua_error,out_of_fuel,St0},_} = run("x = 1 table.unpack({}, 1, 1e8)"),
    ?assertEqual(0, luerl:get_fuel(St0)),
    St1 = luerl:set_fuel(1000, St0),
    ?assertMatch({ok,[1],_}, luerl:do(<<"return x">>, St1)).
