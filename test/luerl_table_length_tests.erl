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

%% File    : luerl_table_length_tests.erl
%% Purpose : The length of a table, which is a border.

-module(luerl_table_length_tests).

-include_lib("eunit/include/eunit.hrl").

do(Code) ->
    {ok,Res,_} = luerl:do(Code, luerl:init()),
    Res.

sequence_test_() ->
    [?_assertEqual([0], do(<<"return #{}">>)),
     ?_assertEqual([1], do(<<"return #{'a'}">>)),
     ?_assertEqual([3], do(<<"return #{'a','b','c'}">>)),
     ?_assertEqual([0], do(<<"return #{x = 1, y = 2}">>)),
     ?_assertEqual([1000], do(<<"local t = {} for i = 1, 1000 do t[i] = i end return #t">>)),
     ?_assertEqual([1000], do(<<"local t = {} for i = 1, 1000 do t[#t+1] = i end return #t">>)),
     ?_assertEqual([1000], do(<<"local t = {} for i = 1, 1000 do table.insert(t, i) end return #t">>))].

shrinking_test_() ->
    [?_assertEqual([2], do(<<"local t = {1,2,3} t[3] = nil return #t">>)),
     ?_assertEqual([0], do(<<"local t = {1,2,3} t[3] = nil t[2] = nil t[1] = nil return #t">>)),
     ?_assertEqual([0], do(<<"local t = {1,2,3} for i = 1, 3 do table.remove(t) end return #t">>)),
     ?_assertEqual([499], do(<<"local t = {} for i = 1, 1000 do t[i] = i end\n"
                               "for i = 1000, 500, -1 do t[i] = nil end return #t">>))].

%% With holes any border is a right answer. Check that it is one.
border_test_() ->
    Border = <<"local n = #t\n"
               "return (n == 0 or t[n] ~= nil) and t[n+1] == nil">>,
    [?_assertEqual([true], do(<<"local t = {1,2,nil,4}\n", Border/binary>>)),
     ?_assertEqual([true], do(<<"local t = {nil,nil,3}\n", Border/binary>>)),
     ?_assertEqual([true], do(<<"local t = {} t[1] = 1 t[2] = 2 t[100] = 100\n", Border/binary>>)),
     ?_assertEqual([true], do(<<"local t = {} for i = 1, 100 do t[i] = i end\n"
                                "for i = 3, 100, 7 do t[i] = nil end\n", Border/binary>>)),
     ?_assertEqual([true], do(<<"local t = {} t[5] = 5 t[5] = nil\n", Border/binary>>))].

%% The length is asked for at every append. It must not walk the table.
append_is_not_quadratic_test_() ->
    {timeout, 60,
     fun () ->
             Code = <<"local t = {} for i = 1, 100000 do t[#t+1] = i end return #t">>,
             {T,[100000]} = timer:tc(fun () -> do(Code) end),
             ?assert(T < 10000000)              %Was minutes
     end}.
