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
    ?assertEqual([false,nil], do(<<"return pcall(error)">>)).

%% The error value comes back as it is, it is not made a string.
error_value_is_returned_test() ->
    ?assertEqual([false,true,7],
                 do(<<"local e = {code = 7}\n"
                      "local ok, v = pcall(error, e)\n"
                      "return ok, v == e, v.code">>)).
