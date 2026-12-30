%% Copyright (C) 2025 Robert Virding, Dave Lucia
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%       http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(luerl_scan_tests).

-include_lib("eunit/include/eunit.hrl").

syntax_error_test() ->
    State = luerl:init(),
    ?assertMatch({error, [{1,luerl_scan, {user,"syntax error near '\"'"}}], []}, luerl:do(<<"print(\"hi)">>, State)).

%% Leveled long comments (--[=[ ]=] etc.), which reference Lua supports at any
%% level. Previously the scanner had no leveled long-comment rules at all, so
%% the line-comment rule `--\[[^[\n].*` matched instead: a single-line leveled
%% comment swallowed the code after its close, and a multi-line one leaked its
%% body into the token stream as executable input.

single_line_leveled_comment_keeps_following_code_test() ->
    ?assertMatch(
        {ok, [{'NAME', 1, <<"a">>}, {'=', 1}, {'NUMERAL', 1, 1}], 2},
        luerl_scan:string("--[=[ c ]=] a = 1\n")
    ).

single_line_level2_comment_keeps_following_code_test() ->
    ?assertMatch(
        {ok, [{'NAME', 1, <<"a">>}, {'=', 1}, {'NUMERAL', 1, 2}], 2},
        luerl_scan:string("--[==[ c ]==] a = 2\n")
    ).

multiline_leveled_comment_body_is_skipped_test() ->
    ?assertMatch(
        {ok, [{'NAME', 3, <<"a">>}, {'=', 3}, {'NUMERAL', 3, 3}], 4},
        luerl_scan:string("--[=[ c\nbody line ]=]\na = 3\n")
    ).

leveled_comment_with_partial_closes_inside_test() ->
    ?assertMatch(
        {ok, [{'NAME', 1, <<"a">>}, {'=', 1}, {'NUMERAL', 1, 4}], 2},
        luerl_scan:string("--[=[ has ]] and ]= inside ]=] a = 4\n")
    ).

%% `--[` / `--[=` / `--[==` ... NOT followed by an opening `[` is an ordinary
%% line comment, as in reference Lua.
bracket_equals_line_comment_test() ->
    ?assertMatch(
        {ok, [{'NAME', 2, <<"a">>}, {'=', 2}, {'NUMERAL', 2, 9}], 3},
        luerl_scan:string("--[=x not a long comment\na = 9\n")
    ).

unfinished_leveled_comment_diagnostic_test() ->
    ?assertMatch(
        {error, {_, luerl_scan, {user, "unfinished long comment"}}, _},
        luerl_scan:string("--[=[ never closed\n")
    ).

unfinished_level2_comment_diagnostic_test() ->
    ?assertMatch(
        {error, {_, luerl_scan, {user, "unfinished long comment"}}, _},
        luerl_scan:string("--[==[ has a ] and ]= inside but never closes\n")
    ).

%% A closed multi-line level-3 comment full of partial-close junk, followed by
%% code containing no `]` at all. Guards the unfinished-comment error rules'
%% conservative [^]]* bodies: with the full body alternation they could eat
%% through the real `]===]` close and out-match it to end of input (leex takes
%% the longest match), turning this valid program into "unfinished long
%% comment".
closed_leveled_comment_with_junk_then_code_test() ->
    ?assertMatch(
        {ok, [{'NAME', 7, <<"a">>}, {'=', 7}, {'NUMERAL', 7, 1}], 8},
        luerl_scan:string("--[===[\n"
                          "x y z [==[ blu foo\n"
                          "]==\n"
                          "]\n"
                          "]=]==]\n"
                          "error error]=]===]\n"
                          "a = 1\n")
    ).

%% End-to-end: the code after a single-line leveled comment actually runs.
leveled_comment_do_test() ->
    State = luerl:init(),
    ?assertMatch(
        {ok, [42], _},
        luerl:do(<<"--[=[ comment ]=] return 42">>, State)
    ).

%% Long strings: content such as "]=" can sit immediately before a level-2
%% close, "]==" before a level-3 close, and so on. Previously the body
%% alternation could not reach the close through such a partial-close prefix
%% and the whole literal fell apart into bracket/equals operator tokens.

leveled_long_string_partial_close_test() ->
    ?assertMatch(
        {ok, [{'NAME', 1, <<"a">>}, {'=', 1}, {'LITERALSTRING', 1, <<"]=">>}], 2},
        luerl_scan:string("a = [==[]=]==]\n")
    ).

leveled_long_string_nested_equals_test() ->
    ?assertMatch(
        {ok,
         [{'NAME', 1, <<"a">>},
          {'=', 1},
          {'LITERALSTRING', 1, <<"[===[[=[]]=][====[]]===]===">>}],
         2},
        luerl_scan:string("a = [====[[===[[=[]]=][====[]]===]===]====]\n")
    ).

level4_long_string_test() ->
    ?assertMatch(
        {ok, [{'NAME', 1, <<"a">>}, {'=', 1}, {'LITERALSTRING', 1, <<"deep">>}], 2},
        luerl_scan:string("a = [====[deep]====]\n")
    ).

%% UTF-8 *bytes* in a string literal pass straight through (em-dash U+2014 =
%% bytes 226,128,148) — reference-Lua behaviour, and what callers get by
%% feeding a binary (luerl:do/2 does binary_to_list/1).
utf8_bytes_in_short_string_test() ->
    ?assertMatch(
        {ok, [{'LITERALSTRING', 1, <<226,128,148>>}], 1},
        luerl_scan:string([$", 226, 128, 148, $"])
    ).

utf8_bytes_in_long_string_test() ->
    ?assertMatch(
        {ok, [{'LITERALSTRING', 1, <<226,128,148>>}], 1},
        luerl_scan:string([$[, $[, 226, 128, 148, $], $]])
    ).

%% A raw Unicode *codepoint* (> 255) was never byte-encoded — the scanner now
%% names that instead of the misleading generic "illegal string" / "illegal
%% long string" reported at the wrong position. (8212 is the em-dash codepoint
%% a unicode:characters_to_list/1 charlist would carry.)
non_byte_codepoint_short_string_diagnostic_test() ->
    ?assertMatch(
        {error, {_, luerl_scan, {user, "invalid byte in string literal" ++ _}}, _},
        luerl_scan:string([$", 8212, $"])
    ).

non_byte_codepoint_long_string_diagnostic_test() ->
    ?assertMatch(
        {error, {_, luerl_scan, {user, "invalid byte in string literal"}}, _},
        luerl_scan:string([$[, $[, 8212, $], $]])
    ).

%% The \z escape skips ALL following whitespace including newlines — its whole
%% purpose is continuing a string literal across lines (Lua 5.2+). Previously
%% only spaces were skipped, so the surviving newline hit the raw-newline check
%% and the literal errored.
z_escape_skips_newlines_test() ->
    ?assertMatch(
        {ok, [{'NAME', 1, <<"a">>}, {'=', 1}, {'LITERALSTRING', 1, <<"xy">>}], 3},
        luerl_scan:string("a = \"x\\z\n   y\"\n")
    ).

%% Decimal literals are converted in one go, so they are the correctly
%% rounded double: previously 9.9995e-05 was 9.999500000000001e-5 and the
%% smallest subnormal 5e-324 underflowed to 0.0.
float_literal_test_() ->
    Do = fun (Lit) ->
                 {ok,[F],_} = luerl:do_dec(<<"return ", Lit/binary>>, luerl:init()),
                 F
         end,
    [?_assertEqual(9.9995e-5, Do(<<"9.9995e-05">>)),
     ?_assertEqual(3.8364681155805944e25, Do(<<"3.8364681155805944e+25">>)),
     ?_assertEqual(5.0e-324, Do(<<"5e-324">>)),
     ?_assertEqual(2.2250738585072014e-308, Do(<<"2.2250738585072014e-308">>)),
     ?_assertEqual(0.0, Do(<<"1e-400">>)),
     ?_assertEqual(0.5, Do(<<".5">>)),
     ?_assertEqual(5.0, Do(<<"5.">>)),
     ?_assertEqual(100.0, Do(<<"1e2">>)),
     ?_assertEqual(42, Do(<<"42">>))].
