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

%% File    : luerl_meta_chain_tests.erl
%% Purpose : __index, __newindex and __call which are not functions,
%%           and form a loop.

-module(luerl_meta_chain_tests).

-include_lib("eunit/include/eunit.hrl").

do(Code) ->
    {ok,Res,_} = luerl:do(Code, luerl:init()),
    Res.

%% A chain of tables is followed to its end.
index_chain_test() ->
    ?assertEqual([<<"found">>,nil],
                 do(<<"local t = {x = 'found'}\n"
                      "for i = 1, 100 do t = setmetatable({}, {__index = t}) end\n"
                      "return t.x, t.y">>)).

newindex_chain_test() ->
    ?assertEqual([1,nil],
                 do(<<"local last = {}\n"
                      "local t = last\n"
                      "for i = 1, 100 do t = setmetatable({}, {__newindex = t}) end\n"
                      "t.x = 1\n"
                      "return last.x, rawget(t, 'x')">>)).

%% A loop of them is an error, where it used to never return.
index_loop_test() ->
    ?assertEqual([false,<<"'__index' chain too long; possibly a loop">>],
                 do(<<"local t = {}\n"
                      "setmetatable(t, {__index = t})\n"
                      "local ok, e = pcall(function() return t.x end)\n"
                      "return ok, e">>)).

index_loop_of_two_test() ->
    ?assertMatch([false,_],
                 do(<<"local a, b = {}, {}\n"
                      "setmetatable(a, {__index = b})\n"
                      "setmetatable(b, {__index = a})\n"
                      "return pcall(function() return a[1] end)">>)).

newindex_loop_test() ->
    ?assertEqual([false,<<"'__newindex' chain too long; possibly a loop">>],
                 do(<<"local t = {}\n"
                      "setmetatable(t, {__newindex = t})\n"
                      "local ok, e = pcall(function() t.x = 1 end)\n"
                      "return ok, e">>)).

%% A key which is there is found without looking at the metatable.
loop_not_followed_for_present_key_test() ->
    ?assertEqual([1],
                 do(<<"local t = {x = 1}\n"
                      "setmetatable(t, {__index = t})\n"
                      "return t.x">>)).

%% A __call which is not a function is called through its own __call.
call_chain_test() ->
    ?assertEqual([<<"called">>],
                 do(<<"local f = setmetatable({}, {__call = function() return 'called' end})\n"
                      "local t = f\n"
                      "for i = 1, 100 do t = setmetatable({}, {__call = t}) end\n"
                      "return t()">>)).

call_loop_test() ->
    ?assertEqual([false,<<"'__call' chain too long; possibly a loop">>],
                 do(<<"local t = {}\n"
                      "setmetatable(t, {__call = t})\n"
                      "local ok, e = pcall(function() return t() end)\n"
                      "return ok, e">>)).
