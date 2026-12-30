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

%% File    : luerl_fuel_oracle_gen.erl
%% Purpose : Seeded generator of small Lua programs for the fuel oracle.
%%
%% The programs mix loops, calls, closures and upvalues, tables with
%% metatables, pcall/error nesting and the library functions which
%% call back into Lua. A program is a tree so it can be shrunk: see
%% shrink/3.
%%
%% Everything random comes from rand seeded with an explicit seed in
%% program/2, so program number I of seed S is always the same text.
%%
%% Features switch on the constructs which are known to break the fuel
%% accounting, so that a hunt can look for new escapes without
%% drowning in the known ones:
%%
%%   fmt_cb         string.format with an argument which can run a
%%                  __tostring metamethod
%%   tostr_any      __tostring metamethods which return any value, and
%%                  functions which return nothing
%%   prim_tostring  __tostring in the metatable of strings and numbers
%%   builtin_mm     library functions used as metamethods: the ones which
%%                  call themselves for ever die of their size
%%   cycles         metatable chains which loop

-module(luerl_fuel_oracle_gen).

-export([program/2,render/1,shrink/3,features/1,ast_size/1]).

-define(MAXD, 4).

features(safe) -> [];
features(all) -> [fmt_cb,tostr_any,prim_tostring];
features(wild) -> [fmt_cb,tostr_any,prim_tostring,builtin_mm,cycles];
features(Fs) when is_list(Fs) -> Fs.

%% program(Seed, Features) -> Ast.

program({S1,S2}, Feats) ->
    %% One integer: small integers in a seed tuple give the same
    %% generator state for many different tuples.
    _ = rand:seed(exsss, S1 * 4294967296 + S2),
    put(luerl_fuel_gen_feats, features(Feats)),
    Env = #{d => 0, loop => false, func => false, params => false,
            ivar => false, vararg => false},
    %% First give the objects and the functions something to do.
    Setup = [ s([V,<<" = ">>,newobj(Env, 45)]) || V <- [<<"o1">>,<<"o2">>,<<"o3">>] ] ++
        [ s([<<"o2 = setmetatable({x = 2}, getmetatable(o1))">>]) || chance(40) ] ++
        [ s([V,<<" = ">>,lambda(Env)]) || V <- [<<"f1">>,<<"f2">>], chance(60) ],
    N = int(3, 8),
    {block,Setup ++ [ top(Env) || _ <- lists:seq(1, N) ]}.

%% Most statements of the main chunk are protected, or the first
%% error would be the end of most programs.

top(E) ->
    case chance(80) of
        true -> s([<<"pcall(function()\n">>,{block,[stmt(E)]},<<"end)">>]);
        false -> stmt(E)
    end.

%% render(Ast) -> Binary.
%%  The whole program: a fixed prelude, the generated body and a
%%  return of everything the body can have changed.

render(Ast) ->
    iolist_to_binary([prelude(),r(Ast),epilogue()]).

prelude() ->
    <<"local probe = probe or function() end\n"
      "local n, a, b, c = 0, 1, 2, 3\n"
      "local s1, s2 = 'ab', 'x1y22z'\n"
      "local t1, t2 = {3, 1, 2}, {x = 1, y = 'q'}\n"
      "local f1, f2, o1, o2, o3\n"
      "local last = 'none'\n"
      "local function note(v) n = n + 1 last = type(v) end\n"
      "local function burn(k) local x = 0 for j = 1, k do x = x + j end return x end\n"
      "local function small(v) return math.max(-9, math.min(99, v)) end\n"
      "f1 = function(p1, p2) return p1 end\n"
      "f2 = function(p1, p2) n = n + 1 return p2, p1 end\n"
      "o1 = setmetatable({x = 1}, {__index = function(t, k) return k end})\n"
      "o2 = setmetatable({}, {__call = function(self, p) return p end,"
      " __len = function() return 2 end})\n"
      "o3 = setmetatable({}, {})\n">>.

epilogue() ->
    <<"return n, last, type(a), type(b), type(c), type(s1), type(s2),"
      " #t1, rawget(_G, 'G1'), rawget(_G, 'G2')\n">>.

r({block,Ss}) -> [ [r(S),$\n] || S <- Ss ];
r({_,Parts}) -> [ r(P) || P <- Parts ];
r(B) when is_binary(B) -> B;
r(L) when is_list(L) -> L.

ast_size({block,Ss}) -> lists:sum([ ast_size(S) || S <- Ss ]);
ast_size({_,Parts}) -> 1 + lists:sum([ ast_size(P) || P <- Parts, is_tuple(P) ]);
ast_size(_) -> 0.

%% Random helpers.

feat(F) -> lists:member(F, get(luerl_fuel_gen_feats)).

int(Lo, Hi) -> Lo + rand:uniform(Hi - Lo + 1) - 1.

pick(L) -> lists:nth(rand:uniform(length(L)), L).

chance(P) -> rand:uniform(100) =< P.

%% choose([{Weight,Fun}]) -> Result of calling one Fun.

choose(Ws) ->
    Ws1 = [ W || {N,_}=W <- Ws, N > 0 ],
    Tot = lists:sum([ N || {N,_} <- Ws1 ]),
    choose(rand:uniform(Tot), Ws1).

choose(R, [{N,F}|_]) when R =< N -> F();
choose(R, [{N,_}|Ws]) -> choose(R - N, Ws).

deep(#{d := D}) -> D >= ?MAXD.
down(#{d := D}=E) -> E#{d := D + 1}.

w(true, N) -> N;
w(false, _) -> 0.

lit(I) -> integer_to_binary(I).

s(Parts) -> {stmt,Parts}.
e(K, Parts) -> {{expr,K},Parts}.

%% block(Env) -> Block.

block(E) -> block(E, int(1, 3)).

block(E0, N) ->
    E = down(E0),
    {block,[ stmt(E) || _ <- lists:seq(1, N) ]}.

%% A function body: statements and often a return.

fbody(E0, RetKind) ->
    E = down(E0),
    Ss = [ stmt(E) || _ <- lists:seq(1, int(0, 3)) ],
    Ret = case RetKind of
              none -> [];
              K ->
                  case feat(tostr_any) andalso chance(12) of
                      true -> [];               %Return nothing at all
                      false -> [s([<<"return ">>,expr(K, E)])]
                  end
          end,
    {block,Ss ++ Ret}.

%% lambda(Env, Params, ReturnKind) -> Node.

lambda(E, Pars, RetKind) ->
    Fe = (inner(E, Pars =:= <<"p1, p2">>))#{vararg := (Pars =:= <<"...">>)},
    e(func, [<<"function(">>,Pars,<<") ">>,fbody(Fe, RetKind),<<" end">>]).

%% The environment inside a new function: no loop to break out of and
%% no varargs of the function around it.

inner(E, Params) ->
    E#{func := true, loop := false, vararg := false, params := Params}.

lambda(E) ->
    Pars = choose([{6,fun () -> <<"p1, p2">> end},
                   {1,fun () -> <<"...">> end}]),
    lambda(E, Pars, pick([any,any,num,str,none])).

%% stmt(Env) -> Node.

stmt(E) ->
    Deep = deep(E),
    Guard = maps:get(func, E),
    choose(
      [%% Simple statements.
       %% Numbers are kept small in the same way. A big one is a big
       %% string.rep, or a big table.unpack through __len, in one
       %% instruction.
       {6,fun () -> s([pick([<<"a">>,<<"b">>,<<"c">>]),<<" = small(">>,expr(num, E),<<")">>]) end},
       %% Strings are cut when they are kept: fuel does not limit how
       %% big a value gets, and s1 = s1 .. s1 in a loop is a lot.
       {3,fun () -> s([pick([<<"s1">>,<<"s2">>]),<<" = string.sub(">>,expr(str, E),
                       <<", 1, 30)">>]) end},
       {3,fun () -> s([<<"t1[">>,expr(num, E),<<"] = ">>,expr(any, E)]) end},
       {2,fun () -> s([<<"t2.">>,pick([<<"x">>,<<"y">>,<<"z">>]),<<" = ">>,expr(any, E)]) end},
       {2,fun () -> s([<<"t1[#t1 + 1] = ">>,expr(num, E)]) end},
       {5,fun () -> s([<<"note(">>,expr(any, E),<<")">>]) end},
       {w(Guard, 5),fun () -> s([<<"burn(">>,lit(int(1, 20)),<<")">>]) end},
       {4,fun () -> use(E) end},
       {2,fun () -> s([pick([<<"G1">>,<<"G2">>]),<<" = small(">>,expr(num, E),<<")">>]) end},
       {3,fun () -> s([ovar(),<<".">>,pick([<<"x">>,<<"y">>]),<<" = ">>,expr(any, E)]) end},
       {2,fun () -> s([ovar(),<<"[">>,expr(num, E),<<"] = ">>,expr(any, E)]) end},
       {4,fun () -> s([fvar(),<<"(">>,expr(any, E),<<", ">>,expr(any, E),<<")">>]) end},
       {3,fun () -> s([ovar(),<<"(">>,expr(any, E),<<")">>]) end},
       {2,fun () -> s([ovar(),<<":">>,pick([<<"m">>,<<"x">>]),<<"(">>,expr(any, E),<<")">>]) end},
       {w(not Deep, 5),fun () -> s([ovar(),<<" = ">>,newobj(E)]) end},
       {w(not Deep, 3),fun () -> s([fvar(),<<" = ">>,lambda(E)]) end},
       {1,fun () -> s([pick([<<"f1 = f2">>,<<"f2 = f1">>,<<"o1 = o2">>,<<"o3 = o1">>])]) end},
       %% Two objects with one metatable: __eq wants that.
       {3,fun () -> s([ovar(),<<" = setmetatable({x = ">>,leaf(num, E),
                       <<"}, getmetatable(">>,ovar(),<<"))">>]) end},
       {3,fun () -> prim_use(E) end},
       {w(feat(cycles), 3),
        fun () -> s([<<"setmetatable(">>,ovar(),<<", {">>,
                     pick([<<"__index">>,<<"__newindex">>,<<"__call">>]),<<" = ">>,ovar(),
                     <<"})">>]) end},
       {1,fun () -> s([pick([<<"table.sort(t1)">>,<<"note(unpack(t1))">>,
                             <<"note(table.unpack(t1, 2, 3))">>,
                             <<"note(table.concat(t1, ', ', 1, 2))">>,
                             <<"note(next(t2))">>,<<"note(rawlen(t1))">>])]) end},
       {1,fun () -> s([<<"collectgarbage()">>]) end},
       {2,fun () -> s([<<"probe()">>]) end},
       {1,fun () -> s([<<"print(">>,expr(any, E),<<")">>]) end},
       {1,fun () -> s([<<"io.write(">>,expr(str, E),<<")">>]) end},
       {2,fun () -> s([<<"table.insert(t1, ">>,expr(num, E),<<")">>]) end},
       {1,fun () -> s([<<"table.remove(t1)">>]) end},
       {w(not Deep, 4),fun () -> s([<<"table.sort(">>,sortable(E),<<", ">>,cmp(E),<<")">>]) end},
       {2,fun () -> s([<<"table.sort({">>,ovar(),<<", ">>,ovar(),<<", ">>,ovar(),<<"})">>]) end},
       {10,fun () -> pcall_stmt(E) end},
       {w(Guard, 9) + 1,fun () -> raise(E) end},
       {2,fun () -> load_stmt(E) end},
       {w(not Deep, 2),fun () -> s([<<"package.preload.m1 = ">>,lambda(E, <<"...">>, any)]) end},
       {2,fun () -> s([pick([<<"package.loaded.m1 = nil">>,<<"require('m1')">>,
                             <<"note(require('m1'))">>])]) end},
       {w(not Deep, 1),
        fun () -> s([<<"setmetatable(">>,pick([<<"package.loaded">>,<<"package.preload">>]),
                     <<", {__index = ">>,lambda(E, <<"p1, p2">>, pick([any,none])),
                     <<", __newindex = function(t, k, v) ">>,fbody(inner(E, false), none),
                     <<" rawset(t, k, v) end})">>]) end},
       {w(not Deep, 2),fun () -> gmeta(E) end},
       {w(not Deep, 2),fun () -> primmeta(E) end},
       {w(maps:get(loop, E), 3),
        fun () -> s([<<"if ">>,expr(bool, E),<<" then break end">>]) end},
       {w(Guard, 3),
        fun () -> s([<<"if ">>,expr(bool, E),<<" then return ">>,expr(any, E),<<" end">>]) end},
       %% Compound statements.
       {w(not Deep, 5),
        fun () -> s([<<"if ">>,expr(bool, E),<<" then\n">>,block(E),
                     <<"else\n">>,block(E),<<"end">>]) end},
       {w(not Deep, 5),
        fun () -> s([<<"for i = 1, ">>,lit(int(0, 4)),<<" do\n">>,
                     block(E#{loop := true, ivar := true}),<<"end">>]) end},
       {w(not Deep, 1),
        fun () -> s([<<"for i = ">>,lit(int(0, 4)),<<", 1, -1 do\n">>,
                     block(E#{loop := true, ivar := true}),<<"end">>]) end},
       {w(not Deep, 3),
        fun () -> s([<<"do local w = 0 while w < ">>,lit(int(0, 3)),
                     <<" do w = w + 1\n">>,block(E#{loop := true}),<<"end end">>]) end},
       {w(not Deep, 2),
        fun () -> s([<<"do local w = 0 repeat w = w + 1\n">>,block(E#{loop := true}),
                     <<"until w >= ">>,lit(int(1, 3)),<<" end">>]) end},
       {w(not Deep, 4),
        fun () -> s([<<"for k, v in ">>,iter(E),<<" do\n">>,
                     block(E#{loop := true}),<<"end">>]) end},
       {w(not Deep, 2),
        fun () -> s([<<"do local ">>,pick([<<"a">>,<<"n">>,<<"s1">>,<<"t1">>]),<<" = ">>,
                     expr(num, E),<<"\n">>,block(E),<<"end">>]) end},
       {w(not Deep, 3),
        fun () -> s([<<"note((">>,lambda(E),<<")(">>,expr(any, E),<<", ">>,expr(any, E),<<"))">>]) end}
      ]).

%% prim_use(Env) -> Node.
%%  Index, call and operate on values which are not tables. This does
%%  something only after one of them was given a metatable.

prim_use(E) ->
    V = pick([<<"a">>,<<"s1">>,<<"t2.nope">>,<<"true">>,<<"f1">>]),
    V1 = case V of
             <<"true">> -> <<"(true)">>;
             _ -> V
         end,
    choose([{3,fun () -> s([<<"note(">>,V1,<<".zz)">>]) end},
            {2,fun () -> s([<<"note(">>,V1,<<"(1))">>]) end},
            {2,fun () -> s([<<"note(">>,V1,<<":zz(1))">>]) end},
            {2,fun () -> s([pick([<<"a">>,<<"s1">>,<<"t2.nope">>,<<"f1">>]),<<".zz = ">>,
                            expr(any, E)]) end},
            {1,fun () -> s([<<"note(">>,V1,<<" + 1)">>]) end},
            {1,fun () -> s([<<"note(">>,V1,<<" .. ">>,ovar(),<<")">>]) end},
            {1,fun () -> s([<<"note(#">>,V1,<<")">>]) end},
            {1,fun () -> s([<<"note(">>,V1,<<" < ">>,V1,<<")">>]) end},
            {1,fun () -> s([<<"note(tostring(">>,V1,<<"))">>]) end}]).

%% use(Env) -> Node.
%%  Something which runs a metamethod of one of the objects.

use(_E) ->
    O = ovar(),
    O2 = ovar(),
    s([<<"note(">>,
       pick([[<<"tostring(">>,O,<<")">>],
             [<<"#">>,O],
             [O,<<" + 1">>],
             [<<"- ">>,O],
             [O,<<" .. 'x'">>],
             [O,<<" == ">>,O2],
             [O,<<" < ">>,O2],
             [O,<<" <= ">>,O2],
             [O,<<"(1, 2)">>],
             [O,<<".zz">>],
             [O,<<":zz(1)">>],
             [<<"pairs(">>,O,<<")">>],
             [<<"ipairs(">>,O,<<")">>],
             [<<"table.unpack(">>,O,<<")">>],
             [<<"string.gsub('a1b2', '%a', ">>,O,<<")">>],
             [<<"table.sort({">>,O,<<", ">>,O2,<<", ">>,O,<<"})">>],
             [<<"error(">>,O,<<")">>],
             [<<"print(">>,O,<<")">>]] ++
            [ [<<"string.format('%s', ">>,O,<<")">>] || feat(fmt_cb) ] ++
            [ [<<"string.format('%s %d', ">>,O,<<", ">>,O2,<<")">>] || feat(fmt_cb) ]),
       <<")">>]).

ovar() -> pick([<<"o1">>,<<"o2">>,<<"o3">>]).
fvar() -> pick([<<"f1">>,<<"f2">>]).

%% raise(Env) -> Node.

raise(E) ->
    choose([{4,fun () -> s([<<"error(">>,expr(any, E),<<")">>]) end},
            {2,fun () -> s([<<"error(">>,expr(str, E),<<", 0)">>]) end},
            {2,fun () -> s([<<"error(">>,ovar(),<<")">>]) end},
            {2,fun () -> s([<<"assert(">>,expr(bool, E),<<", ">>,expr(any, E),<<")">>]) end},
            {1,fun () -> s([<<"error()">>]) end}]).

%% pcall_stmt(Env) -> Node.
%%  Something which can fail, called protected.

pcall_stmt(E) ->
    Call = pcall_call(E),
    choose([{3,fun () -> s([<<"if ">>,Call,<<" then n = n + 1 else n = n + 2 end">>]) end},
            {3,fun () -> s([<<"do local ok, e = ">>,Call,<<" note(ok) note(e) end">>]) end},
            {2,fun () -> s([<<"note(select('#', ">>,Call,<<"))">>]) end},
            {1,fun () -> s([Call]) end}]).

pcall_call(E) ->
    Deep = deep(E),
    A = fun () -> expr(any, E) end,
    P = fun (Parts) -> e(call, [<<"pcall(">>] ++ Parts ++ [<<")">>]) end,
    choose(
      [{w(not Deep, 12),fun () -> P([lambda(E, <<"">>, pick([any,none]))]) end},
       {4,fun () -> P([fvar(),<<", ">>,A(),<<", ">>,A()]) end},
       {3,fun () -> P([<<"error, ">>,A()]) end},
       {2,fun () -> P([<<"error, ">>,ovar()]) end},
       {3,fun () -> P([<<"tostring, ">>,expr(obj, E)]) end},
       {w(feat(fmt_cb), 6),
        fun () -> P([<<"string.format, ">>,pick([<<"'%s'">>,<<"'%s%d'">>,<<"'%d%s'">>,
                                                  <<"'%5s|%q'">>,<<"'%s %s'">>,<<"'%x'">>]),
                     <<", ">>,A(),<<", ">>,A()]) end},
       {w(not Deep, 3),fun () -> P([<<"table.sort, ">>,sortable(E),<<", ">>,cmp(E)]) end},
       {2,fun () -> P([<<"table.sort, {">>,ovar(),<<", ">>,ovar(),<<", 1}">>]) end},
       {3,fun () -> P([<<"string.gsub, ">>,expr(str, E),<<", ">>,pat(),<<", ">>,repl(E)]) end},
       {1,fun () -> P([<<"string.rep, ">>,A(),<<", ">>,lit(int(0, 3))]) end},
       {1,fun () -> P([<<"setmetatable, ">>,A(),<<", ">>,A()]) end},
       {2,fun () -> P([<<"load(">>,chunk(),<<")">>]) end},
       {2,fun () -> P([<<"require, 'm1'">>]) end},
       {1,fun () -> P([<<"next, ">>,A(),<<", ">>,A()]) end},
       {2,fun () -> P([<<"table.unpack, ">>,expr(obj, E)]) end},
       {1,fun () -> P([<<"table.concat, ">>,expr(tbl, E),<<", ">>,expr(str, E)]) end},
       {1,fun () -> P([<<"pcall, ">>,fvar(),<<", ">>,A()]) end},
       {2,fun () -> P([pick([<<"pairs">>,<<"ipairs">>]),<<", ">>,expr(obj, E)]) end},
       {2,fun () -> P([ovar(),<<", ">>,A()]) end},
       {1,fun () -> P([<<"rawset, ">>,A(),<<", ">>,A(),<<", ">>,A()]) end},
       {1,fun () -> P([<<"select, ">>,expr(num, E),<<", ">>,A(),<<", ">>,A()]) end},
       {1,fun () -> P([<<"print, ">>,expr(obj, E)]) end}
      ]).

%% load_stmt(Env) -> Node.

load_stmt(_E) ->
    s([<<"do local ch = load(">>,chunk(),<<") if ch then note(ch()) end end">>]).

chunk() ->
    pick([<<"'G1 = (G1 or 0) + 1 return G1'">>,
          <<"'local x = 0 for i = 1, 5 do x = x + i end G2 = x return x'">>,
          <<"'error(\"L\")'">>,
          <<"'return (function(...) return select(\"#\", ...) end)(1, 2, 3)'">>,
          <<"'G1 = '">>,                        %Syntax error
          <<"'return pcall(error, {})'">>,
          <<"'while (G2 or 0) < 3 do G2 = (G2 or 0) + 1 end'">>,
          <<"'return setmetatable({}, {__index = function(t, k) return k end}).zz'">>]).

%% gmeta(Env) -> Node.
%%  Metamethods on the global table.

gmeta(E) ->
    choose(
      [{3,fun () ->
               s([<<"setmetatable(_G, {__index = ">>,
                  lambda(E, <<"p1, p2">>, pick([num,any])),
                  <<", __newindex = function(t, k, v) ">>,fbody(inner(E, false), none),
                  <<" rawset(t, k, v) end})">>])
       end},
       {1,fun () -> s([<<"setmetatable(_G, nil)">>]) end},
       {2,fun () -> s([pick([<<"note(UNDEF1)">>,<<"UNDEF2 = 1">>,<<"a = (UNDEF3 or 0) + 1">>])]) end}
      ]).

%% primmeta(Env) -> Node.
%%  Metatables of strings and of the other values without tables.

primmeta(E) ->
    Mm = fun () -> mmlist(E, [index,newindex,call,add,concat,len,eq,lt] ++
                              [ tostring || feat(prim_tostring) ]) end,
    choose(
      [{2,fun () -> s([<<"getmetatable('').__index = ">>,
                       lambda(E, <<"p1, p2">>, pick([any,func]))]) end},
       {1,fun () -> s([<<"getmetatable('').__index = string">>]) end},
       {w(feat(prim_tostring), 3),
        fun () -> s([<<"getmetatable('').__tostring = ">>,lambda(E, <<"p1, p2">>, str)]) end},
       {2,fun () -> s([<<"debug.setmetatable(">>,
                       pick([<<"0">>,<<"nil">>,<<"true">>,<<"print">>]),
                       <<", {">>,Mm(),<<"})">>]) end},
       {1,fun () -> s([<<"debug.setmetatable(">>,
                       pick([<<"0">>,<<"nil">>,<<"true">>,<<"print">>]),<<", nil)">>]) end}
      ]).

%% iter(Env) -> Node.
%%  What a generic for loops over.

iter(E) ->
    choose([{3,fun () -> e(iter, [<<"pairs(">>,expr(tbl, E),<<")">>]) end},
            {3,fun () -> e(iter, [<<"ipairs(">>,expr(tbl, E),<<")">>]) end},
            {3,fun () -> e(iter, [<<"pairs(">>,expr(obj, E),<<")">>]) end},
            {2,fun () -> e(iter, [<<"ipairs(">>,expr(obj, E),<<")">>]) end},
            {2,fun () -> e(iter, [<<"next, ">>,expr(tbl, E)]) end},
            {2,fun () -> e(iter, [<<"string.gmatch(">>,expr(str, E),<<", ">>,pat(),<<")">>]) end},
            {w(not deep(E), 2),
             fun () -> e(iter, [lambda(E, <<"p1, p2">>, pick([num,any])),<<", t1, nil">>]) end}]).

pat() -> pick([<<"'%a'">>,<<"'%d+'">>,<<"'.'">>,<<"'(%a)(%d)'">>,<<"'x'">>,<<"''">>,<<"'%'">>]).

repl(E) ->
    choose([{2,fun () -> expr(str, E) end},
            {w(not deep(E), 5),fun () -> lambda(E, <<"p1, p2">>, pick([str,any,none])) end},
            {2,fun () -> expr(tbl, E) end},
            {3,fun () -> expr(obj, E) end}]).

sortable(E) ->
    choose([{3,fun () -> e(tbl, [<<"t1">>]) end},
            {2,fun () -> e(tbl, [<<"{">>,expr(num, E),<<", ">>,expr(num, E),<<", ">>,
                                 expr(num, E),<<", 0}">>]) end},
            {1,fun () -> e(tbl, [<<"{">>,ovar(),<<", ">>,ovar(),<<", ">>,ovar(),<<"}">>]) end}]).

cmp(E) ->
    choose([{4,fun () -> lambda(E, <<"p1, p2">>, bool) end},
            {1,fun () -> e(func, [<<"function(p1, p2) return p1 < p2 end">>]) end},
            {1,fun () -> e(func, [fvar()]) end}]).

%% expr(Kind, Env) -> Node.

expr(K, E) ->
    case deep(E) of
        true -> leaf(K, E);
        false ->
            case chance(2) of
                true when K =/= any -> expr(any, E); %Now and then the wrong type
                _ -> expr_1(K, down(E))
            end
    end.

leaf(num, E) ->
    choose([{5,fun () -> e(num, [lit(int(0, 5))]) end},
            {4,fun () -> e(num, [pick([<<"a">>,<<"b">>,<<"c">>])]) end},
            {w(maps:get(ivar, E), 3),fun () -> e(num, [<<"i">>]) end},
            {1,fun () -> e(num, [pick([<<"0.5">>,<<"-1">>,<<"100">>,<<"#t1">>])]) end}]);
leaf(str, _) ->
    e(str, [pick([<<"''">>,<<"'a'">>,<<"'ab c'">>,<<"'x1y22z'">>,<<"s1">>,<<"s2">>,<<"'%d'">>])]);
leaf(bool, _) -> e(bool, [pick([<<"true">>,<<"false">>])]);
leaf(tbl, _) -> e(tbl, [pick([<<"t1">>,<<"t2">>,<<"{}">>,<<"{1, 2}">>])]);
leaf(obj, _) -> e(obj, [ovar()]);
leaf(func, _) -> e(func, [fvar()]);
leaf(any, E) ->
    choose([{2,fun () -> leaf(num, E) end},
            {2,fun () -> leaf(str, E) end},
            {1,fun () -> leaf(bool, E) end},
            {1,fun () -> leaf(tbl, E) end},
            {2,fun () -> leaf(obj, E) end},
            {1,fun () -> leaf(func, E) end},
            {1,fun () -> e(any, [<<"nil">>]) end},
            {w(maps:get(params, E), 4),fun () -> e(any, [pick([<<"p1">>,<<"p2">>])]) end},
            {w(maps:get(vararg, E), 4),fun () -> e(any, [<<"...">>]) end}]).

expr_1(num, E) ->
    N = fun () -> expr(num, E) end,
    choose(
      [{6,fun () -> leaf(num, E) end},
       {5,fun () -> e(num, [<<"(">>,N(),pick([<<" + ">>,<<" - ">>,<<" % ">>,
                                              <<" // ">>,<<" / ">>]),N(),<<")">>]) end},
       %% Integers have no size limit either, so no squaring.
       {1,fun () -> e(num, [<<"(">>,N(),<<" * ">>,lit(int(0, 3)),<<")">>]) end},
       {2,fun () -> e(num, [<<"#">>,expr(pick([tbl,str,obj]), E)]) end},
       {3,fun () -> e(num, [<<"burn(">>,lit(int(1, 30)),<<")">>]) end},
       {2,fun () -> e(num, [<<"(">>,expr(obj, E),<<" + ">>,N(),<<")">>]) end},
       %% With a space: "--" starts a comment.
       {1,fun () -> e(num, [<<"(- ">>,expr(obj, E),<<")">>]) end},
       {2,fun () -> e(num, [pick([<<"(G1 or 0)">>,<<"(G2 or 0)">>,<<"small(t2.x or 0)">>])]) end},
       {1,fun () -> e(num, [<<"(tonumber(">>,expr(str, E),<<") or 0)">>]) end},
       {1,fun () -> e(num, [<<"math.max(">>,N(),<<", ">>,N(),<<")">>]) end},
       {1,fun () -> e(num, [<<"select('#', ">>,expr(any, E),<<", ">>,expr(any, E),<<")">>]) end},
       {2,fun () -> e(num, [fvar(),<<"(">>,expr(any, E),<<")">>]) end},
       {2,fun () -> e(num, [<<"small((">>,expr(obj, E),<<").">>,pick([<<"x">>,<<"y">>]),<<" or 0)">>]) end},
       {1,fun () -> e(num, [<<"small(t1[">>,N(),<<"] or 0)">>]) end},
       {1,fun () -> e(num, [<<"(">>,expr(obj, E),<<")(">>,N(),<<")">>]) end}
      ]);
expr_1(str, E) ->
    S = fun () -> expr(str, E) end,
    choose(
      [{6,fun () -> leaf(str, E) end},
       {3,fun () -> e(str, [<<"(">>,S(),<<" .. ">>,S(),<<")">>]) end},
       {2,fun () -> e(str, [<<"(">>,S(),<<" .. ">>,expr(num, E),<<")">>]) end},
       {2,fun () -> e(str, [<<"(">>,expr(obj, E),<<" .. ">>,S(),<<")">>]) end},
       {4,fun () -> e(str, [<<"tostring(">>,expr(any, E),<<")">>]) end},
       {1,fun () -> e(str, [<<"string.rep(">>,S(),<<", ">>,lit(int(0, 3)),<<")">>]) end},
       {1,fun () -> e(str, [<<"string.sub(">>,S(),<<", ">>,lit(int(0, 3)),<<", ">>,
                            lit(int(1, 4)),<<")">>]) end},
       {1,fun () -> e(str, [<<"(">>,S(),<<"):upper()">>]) end},
       {2,fun () -> e(str, [<<"string.format(">>,
                            pick([<<"'%d', ">>,<<"'%5.2f', ">>,<<"'%x', ">>,<<"'%c', ">>]),
                            expr(num, E),<<")">>]) end},
       {1,fun () -> e(str, [<<"string.format(">>,pick([<<"'%s', ">>,<<"'%q', ">>]),
                            leaf(str, E),<<")">>]) end},
       {w(feat(fmt_cb), 4),
        fun () -> e(str, [<<"string.format(">>,
                          pick([<<"'%s', ">>,<<"'%s%d', ">>,<<"'%q %s', ">>,<<"'%d', ">>]),
                          expr(any, E),<<", ">>,expr(any, E),<<")">>]) end},
       {3,fun () -> e(str, [<<"(string.gsub(">>,S(),<<", ">>,pat(),<<", ">>,repl(E),<<"))">>]) end},
       {1,fun () -> e(str, [<<"table.concat({">>,S(),<<", ">>,S(),<<"}, ">>,S(),<<")">>]) end},
       {1,fun () -> e(str, [<<"type(">>,expr(any, E),<<")">>]) end},
       {1,fun () -> e(str, [<<"(string.match(">>,S(),<<", ">>,pat(),<<") or '')">>]) end}
      ]);
expr_1(bool, E) ->
    N = fun () -> expr(num, E) end,
    O = fun () -> expr(obj, E) end,
    B = fun () -> expr(bool, E) end,
    choose(
      [{3,fun () -> leaf(bool, E) end},
       {4,fun () -> e(bool, [<<"(">>,N(),pick([<<" < ">>,<<" == ">>,<<" >= ">>,<<" ~= ">>]),
                             N(),<<")">>]) end},
       {4,fun () -> e(bool, [<<"(">>,O(),pick([<<" == ">>,<<" < ">>,<<" <= ">>,<<" ~= ">>,
                                               <<" > ">>]),O(),<<")">>]) end},
       {1,fun () -> e(bool, [<<"(">>,O(),<<" < ">>,N(),<<")">>]) end},
       {2,fun () -> e(bool, [<<"(not ">>,B(),<<")">>]) end},
       {2,fun () -> e(bool, [<<"(">>,B(),pick([<<" and ">>,<<" or ">>]),B(),<<")">>]) end},
       {2,fun () -> e(bool, [<<"(">>,expr(any, E),<<" == nil)">>]) end},
       {1,fun () -> e(bool, [<<"rawequal(">>,expr(any, E),<<", ">>,expr(any, E),<<")">>]) end},
       {1,fun () -> e(bool, [<<"(">>,expr(str, E),<<" < ">>,expr(str, E),<<")">>]) end}
      ]);
expr_1(tbl, E) ->
    choose(
      [{5,fun () -> leaf(tbl, E) end},
       {2,fun () -> e(tbl, [<<"{">>,expr(num, E),<<", ">>,expr(num, E),<<"}">>]) end},
       {2,fun () -> e(tbl, [<<"{x = ">>,expr(any, E),<<", y = ">>,expr(any, E),<<"}">>]) end},
       {1,fun () -> e(tbl, [<<"{">>,expr(str, E),<<", ">>,expr(str, E),<<"}">>]) end},
       {1,fun () -> e(tbl, [<<"table.pack(">>,expr(any, E),<<", ">>,expr(any, E),<<")">>]) end},
       {1,fun () -> e(tbl, [<<"{">>,expr(obj, E),<<", ">>,expr(obj, E),<<"}">>]) end}
      ]);
expr_1(obj, E) ->
    choose([{5,fun () -> leaf(obj, E) end},
            {4,fun () -> newobj(E) end}]);
expr_1(func, E) ->
    choose([{3,fun () -> leaf(func, E) end},
            {4,fun () -> lambda(E) end}]);
expr_1(any, E) ->
    choose([{3,fun () -> expr_1(num, E) end},
            {3,fun () -> expr_1(str, E) end},
            {1,fun () -> expr_1(bool, E) end},
            {1,fun () -> expr_1(tbl, E) end},
            {3,fun () -> expr_1(obj, E) end},
            {1,fun () -> expr_1(func, E) end},
            {2,fun () -> leaf(any, E) end}]).

%% newobj(Env) -> Node.
%%  A table with a metatable of generated metamethods.

newobj(E) -> newobj(E, 22).

newobj(E, Percent) ->
    All = [index,newindex,call,tostring,len,eq,lt,le,concat,add,unm,pairs,ipairs,name],
    Ms = [ M || M <- All, chance(Percent) ],
    e(obj, [<<"setmetatable({x = ">>,leaf(num, E),<<"}, {">>,mmlist(E, Ms),<<"})">>]).

mmlist(E, Ms) ->
    e(mms, lists:join(<<", ">>, [ mm(M, E) || M <- Ms ])).

mm(index, E) ->
    choose([{4,fun () -> e(mm, [<<"__index = ">>,mmfun(E, <<"p1, p2">>, any)]) end},
            {2,fun () -> e(mm, [<<"__index = ">>,leaf(tbl, E)]) end},
            {w(feat(cycles), 3),fun () -> e(mm, [<<"__index = ">>,ovar()]) end}]);
mm(newindex, E) ->
    choose([{3,fun () -> e(mm, [<<"__newindex = function(t, k, v) ">>,
                                fbody(inner(E, false), none),
                                pick([<<" rawset(t, k, v)">>,<<"">>]),<<" end">>]) end},
            {2,fun () -> e(mm, [<<"__newindex = ">>,leaf(tbl, E)]) end},
            {w(feat(cycles), 3),fun () -> e(mm, [<<"__newindex = ">>,ovar()]) end}]);
mm(call, E) ->
    choose([{5,fun () -> e(mm, [<<"__call = ">>,mmfun(E, <<"p1, p2">>, any)]) end},
            {w(feat(cycles), 2),fun () -> e(mm, [<<"__call = ">>,ovar()]) end},
            {w(feat(builtin_mm), 2),fun () -> e(mm, [<<"__call = pcall">>]) end}]);
mm(tostring, E) ->
    choose([{5,fun () ->
                    case feat(tostr_any) of
                        true -> e(mm, [<<"__tostring = ">>,mmfun(E, <<"p1, p2">>, pick([str,any]))]);
                        false ->
                            %% Always a string, whatever the body
                            %% does: it has no return of its own.
                            e(mm, [<<"__tostring = function(p1, p2) ">>,
                                   fbody((inner(E, true))#{func := false}, none),
                                   <<" return 'obj' end">>])
                    end
            end},
            {w(feat(builtin_mm), 2),fun () -> e(mm, [<<"__tostring = tostring">>]) end}]);
mm(len, E) ->
    choose([{5,fun () -> e(mm, [<<"__len = ">>,mmfun(E, <<"p1, p2">>, num)]) end},
            {w(feat(builtin_mm), 1),fun () -> e(mm, [<<"__len = table.unpack">>]) end}]);
mm(eq, E) -> e(mm, [<<"__eq = ">>,mmfun(E, <<"p1, p2">>, bool)]);
mm(lt, E) -> e(mm, [<<"__lt = ">>,mmfun(E, <<"p1, p2">>, bool)]);
mm(le, E) -> e(mm, [<<"__le = ">>,mmfun(E, <<"p1, p2">>, bool)]);
mm(concat, E) -> e(mm, [<<"__concat = ">>,mmfun(E, <<"p1, p2">>, str)]);
mm(add, E) -> e(mm, [<<"__add = ">>,mmfun(E, <<"p1, p2">>, num)]);
mm(unm, E) -> e(mm, [<<"__unm = ">>,mmfun(E, <<"p1, p2">>, num)]);
mm(pairs, E) ->
    choose([{4,fun () -> e(mm, [<<"__pairs = function(p1, p2) ">>,
                                fbody(inner(E, true), none),
                                <<" return next, t2, nil end">>]) end},
            {w(feat(builtin_mm), 2),fun () -> e(mm, [<<"__pairs = pairs">>]) end}]);
mm(ipairs, E) ->
    e(mm, [<<"__ipairs = function(p1, p2) ">>,
           fbody(inner(E, true), none),
           <<" return ipairs(t1) end">>]);
mm(name, _) -> e(mm, [<<"__name = 'Named'">>]).

%% A metamethod: a new function or one of the function variables.

mmfun(E, Pars, K) ->
    choose([{6,fun () -> lambda(E, Pars, K) end},
            {1,fun () -> e(func, [fvar()]) end}]).

%% shrink(Ast, Pred, Budget) -> Ast.
%%  Greedy hierarchical reduction: drop statements, pull blocks out of
%%  the statements around them, and replace expressions by the
%%  smallest of their kind, for as long as Pred still holds. Pred is
%%  called at most Budget times.

shrink(Ast, Pred, Budget) ->
    {Ast1,_} = shrink_loop(Ast, Pred, Budget),
    Ast1.

shrink_loop(Ast, Pred, Budget) ->
    try_cands(cands(Ast), Ast, Pred, Budget).

try_cands([C|Cs], Ast, Pred, B) when B > 0 ->
    case Pred(C) of
        true -> shrink_loop(C, Pred, B - 1);
        false -> try_cands(Cs, Ast, Pred, B - 1)
    end;
try_cands(_, Ast, _, B) -> {Ast,B}.

cands({block,Ss}) ->
    Idx = lists:seq(1, length(Ss)),
    Del = [ {block,del(I, Ss)} || I <- Idx ],
    Hoist = [ {block,splice(I, Ss, Bs)} ||
                I <- Idx, {block,Bs} <- blocks(lists:nth(I, Ss)) ],
    Deep = [ {block,setnth(I, Ss, S1)} || I <- Idx, S1 <- cands(lists:nth(I, Ss)) ],
    Del ++ Hoist ++ Deep;
cands({{expr,mms},Parts}) ->
    %% Drop one metamethod at a time, then look inside them.
    Ms = [ P || P <- Parts, is_tuple(P) ],
    Idx = lists:seq(1, length(Ms)),
    Join = fun (L) -> {{expr,mms},lists:join(<<", ">>, L)} end,
    [ Join(del(I, Ms)) || I <- Idx ] ++
        [ Join(setnth(I, Ms, M1)) || I <- Idx, M1 <- cands(lists:nth(I, Ms)) ];
cands({K,Parts}) ->
    Idx = [ I || I <- lists:seq(1, length(Parts)), is_tuple(lists:nth(I, Parts)) ],
    Self = case K of
               {expr,Kind} ->
                   [ M || M <- minimal(Kind), M =/= {K,Parts} ] ++
                       [ D || P <- Parts, D <- same_kind(P, K) ];
               _ -> []
           end,
    Deep = [ {K,setnth(I, Parts, P1)} || I <- Idx, P1 <- cands(lists:nth(I, Parts)) ],
    Self ++ Deep;
cands(_) -> [].

%% The nearest blocks below a node.

blocks({block,_}=B) -> [B];
blocks({_,Parts}) -> lists:append([ blocks(P) || P <- Parts ]);
blocks(_) -> [].

%% The nearest expressions of the same kind below a node.

same_kind({K,_}=N, K) -> [N];
same_kind({block,Ss}, K) -> lists:append([ same_kind(S, K) || S <- Ss ]);
same_kind({_,Parts}, K) -> lists:append([ same_kind(P, K) || P <- Parts ]);
same_kind(_, _) -> [].

minimal(num) -> [e(num, [<<"0">>])];
minimal(str) -> [e(str, [<<"''">>])];
minimal(bool) -> [e(bool, [<<"true">>]),e(bool, [<<"false">>])];
minimal(tbl) -> [e(tbl, [<<"{}">>])];
minimal(obj) -> [e(obj, [<<"o3">>])];
minimal(func) -> [e(func, [<<"f1">>])];
minimal(any) -> [e(any, [<<"nil">>]),e(any, [<<"0">>])];
minimal(_) -> [].

del(I, L) -> lists:sublist(L, I - 1) ++ lists:nthtail(I, L).

splice(I, L, New) -> lists:sublist(L, I - 1) ++ New ++ lists:nthtail(I, L).

setnth(I, L, X) -> lists:sublist(L, I - 1) ++ [X|lists:nthtail(I, L)].
