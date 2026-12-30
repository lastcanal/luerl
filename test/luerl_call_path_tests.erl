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

%% File    : luerl_call_path_tests.erl
%% Purpose : Calling a function by its path when the lookup fails.

-module(luerl_call_path_tests).

-include_lib("eunit/include/eunit.hrl").

setup() ->
    {ok,_,St} = luerl:do(<<"lib = {f = function(x) return x + 1 end}\n"
                           "bad = setmetatable({}, {__index = function() error('no such thing', 0) end})\n">>,
                         luerl:init()),
    St.

path_test() ->
    ?assertMatch({ok,[2],_}, luerl:call_function([<<"lib">>,<<"f">>], [1], setup())).

%% An __index on the way can fail. That is an error to return, with
%% its state, and not a badmatch.
failing_lookup_test() ->
    ?assertMatch({lua_error,{error_call,[<<"no such thing">>|_]},_},
                 luerl:call_function([<<"bad">>,<<"f">>], [1], setup())).

failing_lookup_method_dec_test() ->
    ?assertMatch({lua_error,{error_call,[<<"no such thing">>|_]},_},
                 luerl:call_method_dec([<<"bad">>,<<"obj">>], <<"m">>, [], setup())).
