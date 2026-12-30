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

%% File    : luerl_str_gsub_tests.erl
%% Purpose : string.gsub with a function or table as the replacement.

-module(luerl_str_gsub_tests).

-include_lib("eunit/include/eunit.hrl").

do(Code) ->
    {ok,Res,_} = luerl:do(Code, luerl:init()),
    Res.

invalid_replacement_value_test() ->
    ?assertMatch([false,<<"invalid replacement value (a table)", _/binary>>],
                 do(<<"local ok, e = pcall(string.gsub, 'ab', '.', function() return {} end)\n"
                      "return ok, e">>)).

%% What the function did for the matches before the bad one is kept.
invalid_replacement_keeps_earlier_effects_test() ->
    ?assertEqual([false,2],
                 do(<<"local n = 0\n"
                      "local ok = pcall(string.gsub, 'ab', '.', function(c)\n"
                      "  n = n + 1\n"
                      "  if c == 'b' then return {} end\n"
                      "end)\n"
                      "return ok, n">>)).

%% And the fuel it used is not given back.
invalid_replacement_keeps_fuel_used_test() ->
    Code = <<"for i = 1, 100 do\n"
             "  pcall(string.gsub, 'ab', '.', function(c)\n"
             "    if c == 'b' then return {} end\n"
             "    for j = 1, 1000 do end\n"
             "  end)\n"
             "end">>,
    {ok,_,St} = luerl:do(Code, luerl:set_fuel(10000000, luerl:init())),
    ?assert(10000000 - luerl:get_fuel(St) > 100 * 1000).
