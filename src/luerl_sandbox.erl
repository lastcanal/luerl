%% Copyright (c) 2013-2025 Robert Virding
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

%% File    : luerl_sandbox.erl
%% Authors : Tyler Butchart
%% Purpose : A sandbox for luerl which limits fuel, time and reductions.

-module(luerl_sandbox).

-include("luerl.hrl").

?MODULEDOC( """
Sandboxed execution environment for Luerl. This module provides a way
to run Lua code with controlled execution, limiting how much it may
run to prevent excessive resource consumption.

The `ControlFlags` is a map or keyword list which can contain the
following fields
```
    #{max_fuel => MaxFuel,              % 1000000, see below
      max_time => MaxTime,              % 100 msecs
      max_reductions => MaxReds,        % none
      spawn_opts => SpawnOpts}          % []
```
`MaxFuel` is the number of instructions the Lua code may run, see
`luerl:set_fuel/2`. `MaxTime` (default 100 msecs) limits the maximum
time to run the string and `MaxReds` limits the number of reductions
(default no max). `SpawnOpts` are spawn options to the process running
the evaluation. The default values are shown as comments. Any other
fields are ignored.

A run which is given none of the three limits has the default ones:
fuel for 1000000 instructions, with the 100 msecs behind it. A run
which is given a limit of its own, `max_time` or `max_reductions`, is
held to what it was given and gets fuel only if it says `max_fuel`, so
callers from before there was fuel see no change.

The limits end a run in different ways. Fuel is counted by the
emulator itself, so when it runs out the Lua code is stopped where it
is and the reply is `{lua_error,out_of_fuel,LuaState}`. The count is
exact and the same from run to run, the state which comes back is
whole and can be run again, and `luerl:get_fuel/1` on the state of any
reply says how much was left. Time and reductions are watched from
outside: when one of them is passed the process is killed and the
reply, `{error,timeout}` or `{error,{reductions,Reds}}`, has no state.
They are still what stops the work fuel does not count, which is
everything a library function does inside its one instruction.

Each run is given `MaxFuel` anew. With `max_fuel => none` the fuel of
the state is left as it is, for a caller which sets it with
`luerl:set_fuel/2` or wants no limit on instructions.
""").

-export([init/0,init/1,init/2,
         run/1,run/2,run/3,run/4,run/5]).

-define(LUERL_GLOBAL, '_G').
-define(SANDBOXED_VALUE, sandboxed).
-define(SANDBOXED_GLOBALS, [
        [?LUERL_GLOBAL, io],
        [?LUERL_GLOBAL, file],
        [?LUERL_GLOBAL, os, execute],
        [?LUERL_GLOBAL, os, exit],
        [?LUERL_GLOBAL, os, getenv],
        [?LUERL_GLOBAL, os, remove],
        [?LUERL_GLOBAL, os, rename],
        [?LUERL_GLOBAL, os, tmpname],
        [?LUERL_GLOBAL, package],
        [?LUERL_GLOBAL, load],
        [?LUERL_GLOBAL, loadfile],
        [?LUERL_GLOBAL, require],
        [?LUERL_GLOBAL, dofile],
        [?LUERL_GLOBAL, load],
        [?LUERL_GLOBAL, loadfile],
        [?LUERL_GLOBAL, loadstring]
    ]).

%% The controlflags for controlling the execition.

-type controlflags() :: #{atom() := term()} | [{atom(),term()}].

-type sandboxtable() :: [[atom()]].

-define(MAX_TIME, 100).
-define(MAX_FUEL, 1000000).

%% Define IS_MAP/1 macro for is_map/1 bif.
-ifdef(HAS_MAPS).
-define(IS_MAP(T), is_map(T)).
-else.
-define(IS_MAP(T), false).
-endif.

?DOC( """
Create a new Luerl state with the standard sandboxing.
""").

-spec init() -> LuaState when
      LuaState :: luerlstate().

init() ->
  init(luerl:init()).

%% init([, State|TablePaths[, TablePaths]]) -> State

?DOC( """
Take an existing Luerl state and run the default sandboxing on it. Or
create a new Luerl state and run a sandboxing table on it.
""").

-spec init(LuaState) -> LuaState when LuaState :: luerlstate() ;
          (TablePaths) -> LuaState when
      LuaState :: luerlstate(),
      TablePaths :: sandboxtable().

init(TablePaths) when is_list(TablePaths) ->
  init(luerl:init(), TablePaths);
init(St) ->
  init(St, ?SANDBOXED_GLOBALS).

?DOC( """
Take an existing Luerl state and run the `TablePaths` on it to control the sandboxing.
""").

-spec init(LuaState, TablePaths) -> LuaState when
      LuaState :: luerlstate(),
      TablePaths :: [[atom()]].

init(St, []) -> luerl:gc(St);
init(St0, [Path|Tail]) ->
  {ok,St1} = luerl:set_table_keys_dec(Path, ?SANDBOXED_VALUE, St0),
  init(St1, Tail).

%% default_flags(Flags) -> Flags.
%%  The default flags for running the sandboxed process. The default
%%  fuel is for a run which was given no limit. A run which was given
%%  one is from a caller who has chosen how to limit it, and may well
%%  be from before there was fuel.

default_flags(Flags) ->
    Limits = [max_fuel,max_time,max_reductions],
    MaxF = case lists:any(fun (L) -> proplists:is_defined(L, Flags) end, Limits) of
               true -> none;
               false -> ?MAX_FUEL
           end,
    [{max_fuel, MaxF},
     {max_time, ?MAX_TIME},
     {max_reductions, none},
     {spawn_opts, []}].

%% run(String|Binary) -> {Term,State} | {error,Term}.
%% run(String|Binary, State) -> {Term,State} | {error,Term}.
%% run(String|Binary, Flags, State) -> {Term,State} | {error,Term}.
%%  The new interface.

?DOC( """
Run the Lua expression controlled by the default `ControlFlags` in a
new `LuaState` with the default sandboxing.
""").

-spec run(Expression) -> {Reply,LuaState} when
      Expression :: string(),
      LuaState :: luerlstate(),
      Reply :: {ok,Result,LuaState} | Error,
      Result :: luerldata(),
      Error :: term().

run(S) ->
  run(S, init()).

?DOC( """
Run the Lua expression controlled by the default `ControlFlags` in the
`LuaState`.
""").

-spec run(Expression, LuaState) -> {Reply,LuaState} when
      Expression :: string(),
      LuaState :: luerlstate(),
      Reply :: {ok,Result,LuaState} | Error,
      Result :: luerldata(),
      Error :: term().

run(S, St) ->
   do_run(S, default_flags([]), St).

?DOC( """
Run the Lua expression controlled by the `ControlFlags` in the `LuaState`.
""").

-spec run(Expression, ControlFlags, LuaState) -> {Reply,LuaState} when
      Expression :: string(),
      ControlFlags :: controlflags(),
      LuaState :: luerlstate(),
      Reply :: {ok,Result,LuaState} | Error,
      Result :: luerldata(),
      Error :: term().

%% The new interface.
run(S, Flags, St) when ?IS_MAP(Flags) ->
    run(S, maps:to_list(Flags), St);
run(S, Flags, #luerl{}=St) when is_list(Flags) ->
    do_run(S, Flags ++ default_flags(Flags), St);

%% The old interface.
run(S, St, MaxR) when is_integer(MaxR) ->
    run(S, St, MaxR, []);
run(S, St, Flags) when is_list(Flags) ->
    run(S, St, 0, Flags).

%% run(String|Binary|Form[, State[, MaxReductions|Flags[, Flags[, Timeout]]]]) -> {Term,State}|{error,Term}
%%  This is the old interface which still works.

?DOC( """
run(String, LuaState, MaxReds, SpawnOpts)
""").
?DOC( #{deprecated => "Use `run/3`" } ).

run(S, St, MaxR, Flags) ->
    run(S, St, MaxR, Flags, ?MAX_TIME).

?DOC( """
run(String, LuaState, MaxReds, SpawnOpts, Timeout)
""").
?DOC( #{deprecated => "Use `run/3`" } ).

run(S, St, 0, Opts, MaxT) ->
    %% Need to get the old no reductions to the new no reductions.
    run(S, St, none, Opts, MaxT);
run(S, St, MaxR, Opts, MaxT) ->
    %% The old interface has no fuel and is left as it was.
    Flags = [{max_fuel,none},{max_time,MaxT},{max_reductions,MaxR},
             {spawn_opts,Opts}],
    do_run(S, Flags, St).

do_run(S, Flags, St0) ->
    MaxT = proplists:get_value(max_time, Flags),
    Opts = proplists:get_value(spawn_opts, Flags),
    St = set_fuel(proplists:get_value(max_fuel, Flags), St0),
    Runner = start(self(), S, Opts, St),
    case proplists:get_value(max_reductions, Flags) of
        none ->
            receive_response(Runner, MaxT);
        MaxR when is_integer(MaxR), MaxR > 0 ->
            case wait_reductions(Runner, MaxR) of
                {killed, R} ->
                    {error, {reductions, R}};
                ok ->
                    receive_response(Runner, MaxT)
            end;
        _Other ->
            exit(badarg)
    end.

%% set_fuel(MaxFuel, State) -> State.
%%  Each run gets its fuel anew. With none we leave what the state has.

set_fuel(none, St) -> St;
set_fuel(MaxF, St) when is_integer(MaxF), MaxF >= 0 ->
    luerl:set_fuel(MaxF, St);
set_fuel(_Other, _St) -> exit(badarg).

start(Parent, S, Opts, St) ->
    spawn_opt(fun() ->
        try
            Reply = luerl:do(S, St),
            erlang:send(Parent, {self(), Reply})
        catch
            error:Reason ->
                erlang:send(Parent, {self(), {error, Reason}})
        end
     end, Opts).

wait_reductions(Runner, MaxR) ->
    case process_info(Runner, reductions) of
        undefined ->
            %% The process has died.
            ok;
        {reductions, R} when R >= MaxR ->
            exit(Runner, kill),
            {killed, R};
        {reductions, _} ->
	    %% We only check every default MAX_TIME so we don't
	    %% overload the runner process too much.
	    receive after ?MAX_TIME -> ok end,
            wait_reductions(Runner, MaxR)
    end.

receive_response(Runner, Timeout) ->
    receive
        {Runner, Reply} ->
            %% The runner has terminated.
            Reply;
        {error, Error} -> Error
    after
        Timeout ->
            %% Kill the runner as its time is up.
            exit(Runner, kill),
            {error, timeout}
    end.
