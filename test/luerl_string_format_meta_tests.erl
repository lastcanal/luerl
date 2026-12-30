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

%% File    : luerl_string_format_meta_tests.erl
%% Purpose : string.format and the __tostring metamethod of a %s argument.

-module(luerl_string_format_meta_tests).

-include_lib("eunit/include/eunit.hrl").

do(Code) ->
    {ok,Res,_} = luerl:do(Code, luerl:init()),
    Res.

tostring_is_used_test() ->
    ?assertEqual([<<"<obj>    |">>],
                 do(<<"local t = setmetatable({}, {__tostring = function() return 'obj' end})\n"
                      "return string.format('<%s>%4s|', t, '')">>)).

%% An error in the metamethod is that error, not a bad argument.
error_in_tostring_is_kept_test() ->
    ?assertEqual([false,<<"boom">>],
                 do(<<"local t = setmetatable({}, {__tostring = function() error('boom', 0) end})\n"
                      "return pcall(string.format, '%s', t)">>)).

%% What the metamethod did before it failed is not undone.
failing_tostring_keeps_its_effects_test() ->
    ?assertEqual([1],
                 do(<<"local n = 0\n"
                      "local t = setmetatable({}, {__tostring = function() n = n + 1; error('boom') end})\n"
                      "pcall(string.format, '%s', t)\n"
                      "return n">>)).

%% Nor is it undone when a later conversion is the bad argument.
later_badarg_keeps_tostring_effects_test() ->
    ?assertEqual([false,1],
                 do(<<"local n = 0\n"
                      "local t = setmetatable({}, {__tostring = function() n = n + 1; return 'x' end})\n"
                      "local ok = pcall(string.format, '%s %d', t, {})\n"
                      "return ok, n">>)).

%% A bad argument is still a bad argument to format.
badarg_test() ->
    St = luerl:init(),
    ?assertMatch({lua_error,{badarg,format,[<<"%d">>,<<"x">>]},_},
                 luerl:do(<<"return string.format('%d', 'x')">>, St)),
    ?assertMatch({lua_error,{badarg,format,[<<"%y">>,1]},_},
                 luerl:do(<<"return string.format('%y', 1)">>, St)),
    ?assertMatch({lua_error,{badarg,format,[<<"%d">>]},_},
                 luerl:do(<<"return string.format('%d')">>, St)).

%% A metamethod which returns nothing is an error, not a crash.
tostring_returning_nothing_test() ->
    ?assertMatch([false,_],
                 do(<<"local t = setmetatable({}, {__tostring = function() end})\n"
                      "return pcall(string.format, '%s', t)">>)).
