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

%% File    : luerl_pcall_tests.erl
%% Purpose : pcall and the error value it returns.

-module(luerl_pcall_tests).

-include_lib("eunit/include/eunit.hrl").

do(Code) ->
    {ok,Res,_} = luerl:do(Code, luerl:init()),
    Res.

error_string_test() ->
    ?assertEqual([false,<<"boom">>], do(<<"return pcall(error, 'boom', 0)">>)).

no_error_value_test() ->
    ?assertEqual([false,<<"nil">>], do(<<"return pcall(error)">>)).

%% The error value is made a string with its __tostring metamethod.
%% What the metamethod does is kept.
tostring_of_error_value_keeps_its_effects_test() ->
    ?assertEqual([false,<<"an object">>,1],
                 do(<<"local n = 0\n"
                      "local e = setmetatable({}, {__tostring = function()\n"
                      "  n = n + 1\n"
                      "  return 'an object'\n"
                      "end})\n"
                      "local ok, msg = pcall(error, e)\n"
                      "return ok, msg, n">>)).
