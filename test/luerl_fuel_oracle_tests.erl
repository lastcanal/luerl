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

%% File    : luerl_fuel_oracle_tests.erl
%% Purpose : Check instruction fuel against an independent count.
%%
%% The claim under test: a run started with integer fuel N executes at
%% most N emulator instructions whatever the script does, and the fuel
%% it used is the number of instructions it executed.
%%
%% The oracle does not read #luerl.fuel. It counts the calls to
%% luerl_emul:emul_1/7 with call count tracing, which needs no change
%% to the source. emul_1/7 is the instruction dispatch and is called
%% only from emul/7, after the fuel check, so the count is the number
%% of instructions which were really executed. The calls to emul/7 are
%% counted as well: emul/7 minus emul_1/7 is how many times the
%% emulator found the fuel at zero and raised out_of_fuel.
%%
%% For one run with fuel N the oracle then wants:
%%
%%   bound         dispatches =< N
%%   conservation  N - remaining fuel == dispatches
%%   exhausted     an out_of_fuel leaves 0 fuel in the error state
%%   swallowed     out_of_fuel was raised once if that is how the run
%%                 ended and never if it ended another way
%%   probe         at each call of the host function probe(), the fuel
%%                 used so far is the dispatches so far
%%   hang          the run came back, or was at least still executing
%%                 instructions when its time was up
%%
%% A run which was stopped for its size or for its time while it was
%% executing instructions breaks nothing here: fuel limits neither.
%%
%% and for a program which costs U dispatches with a large budget:
%%
%%   threshold_low   with N < U the run ends with out_of_fuel
%%   threshold_high  with N >= U the run ends like the reference
%%   neutrality      with fuel 'infinity' it ends like the reference
%%
%% Call counts are global to the node, so nothing else may run Luerl
%% while a test here is measuring. EUnit runs tests one after another,
%% which is enough.
%%
%% The default run is fast: the directed cases and a fixed list of
%% seeds. A longer hunt is controlled by OS environment variables:
%%
%%   LUERL_FUEL_HUNT=20000      programs for each seed
%%   LUERL_FUEL_SEEDS=1,2,3     the seeds
%%   LUERL_FUEL_FEATURES=wild   feature set of the second random test
%%                              (see luerl_fuel_oracle_gen)
%%
%% or from a shell with luerl_fuel_oracle_tests:hunt(Count, Seed, Features).

-module(luerl_fuel_oracle_tests).

-include_lib("eunit/include/eunit.hrl").

-export([hunt/3,hunt/4,check/1,check/2,measure/2,mark/0,with_oracle/1,report/1]).

%% What is charged one unit of fuel: a call of one of these. If fuel
%% is ever charged somewhere else as well, add that function.
-define(COUNTED, [{luerl_emul,emul_1,7}]).
%% Where the fuel is checked: a call of one of these either goes on to
%% be counted or raises out_of_fuel.
-define(CHECKED, [{luerl_emul,emul,7}]).

-define(WORKER, luerl_fuel_oracle_worker).

-define(CAP, 200000).                           %Budget of a reference run
-define(TIMEOUT, 20000).                        %Of one run, in msecs
-define(MAX_HEAP, 16*1024*1024).                %Of the worker, in words

%%
%% The oracle.
%%

%% with_oracle(Fun) -> Result of Fun.
%%  Count calls while Fun runs.

with_oracle(Fun) ->
    oracle_on(),
    try Fun()
    after oracle_off()
    end.

oracle_on() ->
    lists:foreach(fun ({M,_,_}=MFA) ->
                          {module,M} = code:ensure_loaded(M),
                          1 = erlang:trace_pattern(MFA, true, [call_count])
                  end, ?COUNTED ++ ?CHECKED).

oracle_off() ->
    stop_worker(),
    lists:foreach(fun (MFA) -> erlang:trace_pattern(MFA, false, [call_count]) end,
                  ?COUNTED ++ ?CHECKED).

%% counts() -> {Dispatches,Checks}.
%%  The counts since the oracle was turned on. Reading them costs
%%  nothing, setting them back to zero stops every scheduler, so a run
%%  is measured as a difference.

counts() ->
    {calls(?COUNTED),calls(?CHECKED)}.

calls(MFAs) ->
    lists:sum([ begin
                    {call_count,N} = erlang:trace_info(MFA, call_count),
                    N
                end || MFA <- MFAs ]).

%%
%% The worker.
%%
%% Scripts run in a process of their own, so one which never comes
%% back can be killed. The worker keeps an initialised state, with the
%% host function probe() in it, and the program which was loaded last.
%% Its output goes nowhere.

worker() ->
    case whereis(?WORKER) of
        undefined ->
            Max0 = #{size => ?MAX_HEAP, kill => true, error_logger => false},
            %% Strings are not on the heap. Count them when we can.
            Max1 = case erlang:system_info(otp_release) >= "27" of
                       true -> Max0#{include_shared_binaries => true};
                       false -> Max0
                   end,
            Pid = spawn_opt(fun worker_init/0, [{max_heap_size,Max1}]),
            register(?WORKER, Pid),
            Pid;
        Pid -> Pid
    end.

stop_worker() ->
    case whereis(?WORKER) of
        undefined -> ok;
        Pid ->
            Ref = erlang:monitor(process, Pid),
            exit(Pid, kill),
            receive {'DOWN',Ref,_,_,_} -> ok end
    end.

worker_init() ->
    group_leader(spawn_link(fun () -> sink(0) end), self()),
    worker_loop(install_probe(luerl:init()), none).

worker_loop(St0, Prog) ->
    receive
        {load,From,Code} ->
            %% What the last program left behind is not this one's.
            erlang:garbage_collect(),
            case luerl:load(Code, St0) of
                {ok,Func,St1} ->
                    From ! {?WORKER,self(),ok},
                    worker_loop(St0, {Func,St1});
                Error ->
                    From ! {?WORKER,self(),{compile_error,Error}},
                    worker_loop(St0, none)
            end;
        {run,From,Fuel} ->
            {Func,St1} = Prog,
            Run = fun () -> luerl:call_chunk(Func, luerl:set_fuel(Fuel, St1)) end,
            From ! {?WORKER,self(),execute(Run)},
            worker_loop(St0, Prog);
        {exec,From,Fun} ->
            From ! {?WORKER,self(),execute(fun () -> Fun(St0) end)},
            worker_loop(St0, Prog)
    end.

%% execute(Fun) -> Run.
%%  Fun returns or raises what the Luerl interface functions do.

execute(Fun) ->
    Start = mark(),
    Run = try Fun() of
              {ok,Ret,St} -> ended(ok, Ret, St);
              {lua_error,_,_}=Error -> lua_error(Error);
              {Ret,St} when is_list(Ret) -> ended(ok, Ret, St); %luerl_old
              Other -> #{outcome => other,value => clean(Other),remaining => undefined}
          catch
              error:{lua_error,_,_}=Error -> lua_error(Error);
              Class:Reason ->
                  #{outcome => crash,value => {Class,crash_tag(Reason)},
                    remaining => undefined}
          end,
    %% What ran before the last mark is not part of the run.
    {D0,C0} = get(mark),
    {Ds,Cs} = Start,
    Run#{probes => [ {F,D - D0} || {F,D} <- lists:reverse(get(probes)) ],
         skip => {D0 - Ds,C0 - Cs}}.

%% mark() -> Counts.
%%  The run starts here. A test calls it after its own preparations.

mark() ->
    put(probes, []),
    put(mark, counts()),
    get(mark).

lua_error({lua_error,out_of_fuel,St}) -> ended(out_of_fuel, none, St);
lua_error({lua_error,Error,St}) -> ended(lua_error, Error, St).

ended(Outcome, Value, St) ->
    #{outcome => Outcome,value => clean(Value),remaining => luerl:get_fuel(St)}.

%% clean(Term) -> Term.
%%  Values are compared between runs, and they go from one process to
%%  another: take out what differs for no reason and what is big.

clean(F) when is_function(F) -> 'fun';
clean(R) when is_reference(R) -> ref;
clean(P) when is_pid(P) -> pid;
clean(T) when is_tuple(T), element(1, T) =:= luerl, tuple_size(T) > 10 -> state;
clean(T) when is_tuple(T) -> list_to_tuple(clean(tuple_to_list(T)));
clean([H|T]) -> [clean(H)|clean(T)];
clean(M) when is_map(M) -> maps:map(fun (_, V) -> clean(V) end, M);
clean(X) -> X.

crash_tag(Reason) when is_atom(Reason) -> Reason;
crash_tag(Reason) when is_tuple(Reason), is_atom(element(1, Reason)) ->
    element(1, Reason);
crash_tag(_) -> other.

%% The host function probe(): what fuel the state has, and how many
%% dispatches there have been, when a script calls it.

install_probe(St0) ->
    Probe = fun (_, St) ->
                    {D,_} = counts(),
                    put(probes, [{luerl:get_fuel(St),D}|get(probes)]),
                    {[],St}
            end,
    {ok,St1} = luerl:set_table_keys_dec([probe], Probe, St0),
    St1.

%% sink(Count)
%%  An io server which drops what it is given. It counts the lines the
%%  emulator prints after each instruction when luerl_itrace is set,
%%  which is a second count of the dispatches.

sink(N) ->
    receive
        {io_request,From,ReplyAs,Req} ->
            From ! {io_reply,ReplyAs,ok},
            sink(N + itrace_lines(Req));
        {itrace_count,From} ->
            From ! {itrace_count,N},
            sink(0);
        _ -> sink(N)
    end.

itrace_lines({put_chars,_,Chars}) ->
    try iolist_to_binary(Chars) of
        <<"--------\n">> -> 1;
        _ -> 0
    catch _:_ -> 0
    end;
itrace_lines({requests,Reqs}) -> lists:sum([ itrace_lines(R) || R <- Reqs ]);
itrace_lines(_) -> 0.

%%
%% Measuring one run.
%%

load(Code) -> load(Code, 2).

load(Code, Tries) ->
    W = worker(),
    Ref = erlang:monitor(process, W),
    W ! {load,self(),Code},
    receive
        {?WORKER,W,Reply} ->
            erlang:demonitor(Ref, [flush]),
            put({?MODULE,loaded}, {W,Code}),
            Reply;
        {'DOWN',Ref,_,_,_} when Tries > 1 -> load(Code, Tries - 1);
        {'DOWN',Ref,_,_,Why} -> {compile_error,{died,Why}}
    end.

%% run(Fuel, Timeout) -> Run.
%%  Run the program which was loaded last. A worker which had to be
%%  killed took the program with it.

run(Fuel, Timeout) ->
    {W,Code} = get({?MODULE,loaded}),
    case whereis(?WORKER) of
        W -> ok;
        _ -> ok = load(Code)
    end,
    measure({run,Fuel}, Timeout).

%% measure(Request, Timeout) -> Run.
%%  Request is {run,Fuel}, for the loaded program, or {exec,Fun}.
%%  Run is a map with outcome, value, remaining, probes, dispatches
%%  and raises. The outcomes of a run which did not come back are
%%  'died', when the worker was killed for its size, 'slow', when its
%%  time was up and it was executing instructions, and 'hang', when
%%  it was not.

measure(Req, Timeout) ->
    W = worker(),
    Ref = erlang:monitor(process, W),
    Base = counts(),
    W ! erlang:insert_element(2, Req, self()),
    receive
        {?WORKER,W,Run} ->
            erlang:demonitor(Ref, [flush]),
            counted(Run, Base);
        {'DOWN',Ref,_,_,Why} ->
            counted(#{outcome => died,value => Why,
                      remaining => undefined,probes => []}, Base)
    after Timeout ->
            %% Is it still executing instructions? One instruction
            %% can take long, a garbage collection for one.
            How = still_dispatching(min(Timeout, 2000), 10),
            exit(W, kill),
            receive {'DOWN',Ref,_,_,_} -> ok end,
            receive {?WORKER,W,_} -> ok after 0 -> ok end,
            counted(#{outcome => How,value => none,
                      remaining => undefined,probes => []}, Base)
    end.

still_dispatching(Left, Step) ->
    {D1,_} = counts(),
    receive after Step -> ok end,
    case counts() of
        {D2,_} when D2 > D1 -> slow;
        _ when Left =< 0 -> hang;
        _ -> still_dispatching(Left - Step, Step)
    end.

counted(Run, {D0,C0}) ->
    {D1,C1} = counts(),
    {Ds,Cs} = maps:get(skip, Run, {0,0}),
    D = D1 - D0 - Ds,
    C = C1 - C0 - Cs,
    bump(runs),
    (maps:remove(skip, Run))#{dispatches => D,raises => C - D}.

bump(Key) ->
    put({?MODULE,Key}, counter(Key) + 1).

counter(Key) ->
    case get({?MODULE,Key}) of
        undefined -> 0;
        N -> N
    end.

%% violations(Fuel, Run) -> [{Tag,Fuel,Detail}].
%%  What one run on its own must satisfy.

violations(N, #{outcome := O,dispatches := D,raises := Rs,
                remaining := Rem,probes := Ps}) ->
    Gone = (O =:= hang) orelse (O =:= died) orelse (O =:= slow),
    %% When the library functions take fuel as well it is one of them
    %% which may find there is none left, and not the emulator.
    Raises = case {O,library_fuel()} of
                 {out_of_fuel,true} -> [0,1];
                 {out_of_fuel,false} -> [1];
                 _ -> [0]
             end,
    [ {bound,N,[{dispatches,D}]} || is_integer(N), D > N ] ++
        [ {conservation,N,[{remaining,Rem},{used,N - Rem},{dispatches,D}]} ||
            is_integer(N), is_integer(Rem), not paid(N - Rem, D) ] ++
        [ {conservation,N,[{remaining,Rem}]} || N =:= infinity, is_integer(Rem) ] ++
        [ {exhausted,N,[{remaining,Rem}]} || O =:= out_of_fuel, Rem =/= 0 ] ++
        [ {swallowed,N,[{raises,Rs},{outcome,O}]} ||
            not Gone, not lists:member(Rs, Raises) ] ++
        [ {probe,N,Bad} || is_integer(N), Bad <- [bad_probes(N, Ps)], Bad =/= [] ] ++
        %% Too big and too slow are not what fuel is about.
        [ {hang,N,[{dispatches,D}]} || O =:= hang ].

%% paid(Used, Dispatches) -> boolean().
%%  Was every instruction paid for? The fuel used is the number of
%%  instructions, and where library functions take fuel for their own
%%  work (luerl_lib:use_fuel/2) it is at least that. Less is a refund.

paid(Used, D) ->
    case library_fuel() of
        true -> Used >= D;
        false -> Used =:= D
    end.

library_fuel() ->
    _ = code:ensure_loaded(luerl_lib),
    erlang:function_exported(luerl_lib, use_fuel, 2).

%% cost(ReferenceRun, Cap) -> Fuel | unknown.
%%  The fuel a run needs: with less it must run out. Where the library
%%  functions take fuel too it is only known from the state, and a run
%%  which crashed returned none.

cost(#{dispatches := D,remaining := Rem}, Cap) ->
    case library_fuel() of
        false -> D;
        true when is_integer(Rem) -> Cap - Rem;
        true -> unknown
    end.

bad_probes(N, Ps) ->
    Off = [ [{fuel,F},{used,N - F},{dispatches,D}] ||
              {F,D} <- Ps, is_integer(D), not paid(N - F, D) ],
    Fs = [ F || {F,_} <- Ps ],
    Up = [ went_up || Fs =/= lists:reverse(lists:sort(Fs)) ],
    lists:sublist(Up ++ Off, 2).

%% check(Code) -> [Violation].
%% check(Code, Options) -> [Violation].
%% check_runs(RunFun, Options) -> [Violation].
%%  Everything a program must satisfy. Must be called inside
%%  with_oracle/1. RunFun takes a fuel and returns a Run. Options:
%%
%%    points    how many fuels below the cost to try, or 'all'
%%    cap       the budget of the reference run
%%    timeout   of one run, in msecs

check(Code) -> check(Code, #{}).

check(Code, Opts) ->
    case load(Code) of
        ok ->
            Tmo = maps:get(timeout, Opts, ?TIMEOUT),
            check_runs(fun (N) -> run(N, Tmo) end, Opts);
        {compile_error,Error} -> [{invalid_program,none,Error}]
    end.

check_runs(RunFun, Opts) ->
    Cap = maps:get(cap, Opts, ?CAP),
    Ref = RunFun(Cap),
    put({?MODULE,reference}, Ref),
    V0 = violations(Cap, Ref),
    Broken = [bound,swallowed,hang] -- tags(V0),
    case maps:get(outcome, Ref) of
        %% A reference run which is wrong itself says nothing about
        %% what the other runs should do, and neither does one which
        %% was too big or too slow.
        _ when length(Broken) < 3 -> V0;
        O when O =:= died ; O =:= slow -> V0;
        out_of_fuel ->
            %% It does not end: it must not end with less either.
            V0 ++ below(RunFun, [0,1,17,Cap div 3], Cap + 1, Ref);
        _ ->
            U = cost(Ref, Cap),
            Inf = RunFun(infinity),
            Gone = lists:member(maps:get(outcome, Inf), [hang,died,slow]),
            V1 = violations(infinity, Inf) ++
                [ {neutrality,infinity,differs(Ref, Inf)} ||
                    not Gone, not same(Ref, Inf) ],
            Rest = case tags(V1) of
                       [] when not Gone, is_integer(U) ->
                           below(RunFun, fuels(U, maps:get(points, Opts, 8)), U, Ref);
                       _ -> []
                   end,
            V0 ++ V1 ++ Rest
    end.

below(RunFun, [N|Ns], U, Ref) ->
    Run = RunFun(N),
    Gone = lists:member(maps:get(outcome, Run), [hang,died,slow]),
    Vs = violations(N, Run) ++
        case maps:get(outcome, Run) of
            _ when Gone -> [];
            out_of_fuel when N < U -> [];
            O when N < U -> [{threshold_low,N,[{cost,U},{outcome,O}]}];
            _ ->
                [ {threshold_high,N,differs(Ref, Run)} || not same(Ref, Run) ]
        end,
    %% One run which does not come back is enough.
    case Gone of
        true -> Vs;
        false -> Vs ++ below(RunFun, Ns, U, Ref)
    end;
below(_, [], _, _) -> [].

same(R1, R2) -> differs(R1, R2) =:= [].

differs(R1, R2) ->
    [ {K,maps:get(K, R1),maps:get(K, R2)} ||
        K <- [outcome,value,dispatches], maps:get(K, R1) =/= maps:get(K, R2) ].

%% fuels(Cost, Points) -> [Fuel].
%%  The fuels to try: around zero, around the cost, and some between.

fuels(U, all) -> lists:seq(0, U + 1);
fuels(U, K) when U =< K + 4 -> lists:seq(0, U + 1);
fuels(U, K) ->
    _ = rand:seed(exsss, U * 4294967296 + K),
    lists:usort([0,1,U - 1,U,U + 1|[ rand:uniform(U - 1) || _ <- lists:seq(1, K) ]]).

tags(Vs) -> lists:usort([ T || {T,_,_} <- Vs ]).

%%
%% The oracle itself.
%%

%% The call count is the number of instructions: the emulator's own
%% instruction trace prints one line for each of them.

oracle_counts_every_dispatch_test_() ->
    Progs = [<<"return 1">>,
             <<"local s = 0 for i = 1, 20 do s = s + i end return s">>,
             <<"local t = setmetatable({}, {__index = function(t, k) return k end})\n"
               "local n = 0\n"
               "for k, v in pairs({1, 2, 3}) do n = n + #tostring(t[k]) end\n"
               "return pcall(error, n)">>],
    [ {binary_to_list(P),
       fun () ->
               Run = with_oracle(fun () -> measure({exec,itraced(P)}, ?TIMEOUT) end),
               #{outcome := ok,value := [Lines],dispatches := D} = Run,
               ?assert(D > 0),
               ?assertEqual(Lines, D)
       end} || P <- Progs ].

itraced(Code) ->
    fun (St0) ->
            {ok,Func,St1} = luerl:load(Code, St0),
            put(luerl_itrace, true),
            {ok,_,St2} = luerl:call_chunk(Func, St1),
            erase(luerl_itrace),
            group_leader() ! {itrace_count,self()},
            receive {itrace_count,Lines} -> {ok,[Lines],St2} end
    end.

%% The oracle sees a refund. This host function calls back into Lua
%% and, when that fails, carries on with the state it was called with,
%% which is the mistake the tests below look for in Luerl itself.

oracle_sees_a_refund_test() ->
    Leaky = fun ([F|As], St0) ->
                    case luerl:call_function(F, As, St0) of
                        {ok,Ret,St1} -> {Ret,St1};
                        {lua_error,_,_} -> {[false],St0}
                    end
            end,
    Code = <<"local function burn() local x = 0 for i = 1, 50 do x = x + i end error('e') end\n"
             "for i = 1, 3 do leaky(burn) end">>,
    Vs = with_oracle(
           fun () ->
                   Exec = fun (N) ->
                                  fun (St0) ->
                                          {ok,St1} = luerl:set_table_keys_dec([leaky], Leaky, St0),
                                          luerl:do(Code, luerl:set_fuel(N, St1))
                                  end
                          end,
                   check_runs(fun (N) -> measure({exec,Exec(N)}, ?TIMEOUT) end,
                              #{points => 40})
           end),
    ?assert(lists:member(conservation, tags(Vs))),
    ?assert(lists:member(bound, tags(Vs))),
    ?assert(lists:member(swallowed, tags(Vs))).

%%
%% Directed cases.
%%
%% Each case is the body of a function called three times under pcall.
%% work(i) burns some instructions and fails every third time it is
%% called, so every construct runs to the end, fails after it has used
%% fuel and is tried again. Every fuel from zero to the cost of the
%% program is tried, so the fuel also runs out at every instruction of
%% every callback.

directed(Body) ->
    iolist_to_binary(
      [<<"local n = 0\n"
         "local function burn(k) local x = 0 for j = 1, k do x = x + j end return x end\n"
         "local function work(i)\n"
         "  n = n + 1 burn(2)\n"
         "  if n % 3 == 2 then error('stop') end\n"
         "  return i\n"
         "end\n"
         "local function case(i)\n">>,Body,<<"\nend\n"
         "local r = 0\n"
         "for i = 1, 3 do\n"
         "  local ok, e = pcall(case, i)\n"
         "  r = r + (ok and 10 or 100)\n"
         "end\n"
         "return r, n\n">>]).

%% These hold.

directed_cases() ->
    [{"a function call",
      "return work(i)"},
     {"recursion through an upvalue",
      "local function fib(k) if k < 2 then return work(i) end return fib(k - 1) + fib(k - 2) end\n"
      "return fib(3)"},
     {"__index function",
      "local o = setmetatable({}, {__index = function(t, k) return work(i) end})\n"
      "return o.x, o[1]"},
     {"__index function finding a method",
      "local o = setmetatable({}, {__index = function(t, k) work(i)\n"
      "  return function(self) return work(i) end end})\n"
      "return o:m()"},
     {"__index table chain",
      "local base = setmetatable({}, {__index = function(t, k) return work(i) end})\n"
      "local o = setmetatable({}, {__index = setmetatable({}, {__index = base})})\n"
      "return o.x"},
     {"__newindex function",
      "local o = setmetatable({}, {__newindex = function(t, k, v) work(i) end})\n"
      "o.x = 1 o[1] = 2"},
     {"__index of the global table",
      "setmetatable(_G, {__index = function(t, k) return work(i) end})\n"
      "local v = UNDEFINED\n"
      "setmetatable(_G, nil)\n"
      "return v"},
     {"__newindex of the global table",
      "setmetatable(_G, {__newindex = function(t, k, v) work(i) end})\n"
      "UNDEFINED = 1\n"
      "setmetatable(_G, nil)"},
     {"__len",
      "return #setmetatable({}, {__len = function() return work(i) end})"},
     {"arithmetic metamethods",
      "local f = function(x, y) return work(i) end\n"
      "local o = setmetatable({}, {__add = f, __sub = f, __mul = f, __div = f, __mod = f,\n"
      "  __pow = f, __idiv = f, __unm = f, __band = f, __bor = f, __bxor = f, __shl = f,\n"
      "  __shr = f, __bnot = f})\n"
      "pcall(function() return o + 1 end) pcall(function() return 1 - o end)\n"
      "pcall(function() return o * o end) pcall(function() return o / 2 end)\n"
      "pcall(function() return o % 2 end) pcall(function() return o ^ 2 end)\n"
      "pcall(function() return o // 2 end) pcall(function() return o & 1 end)\n"
      "pcall(function() return o | 1 end) pcall(function() return o ~ 1 end)\n"
      "pcall(function() return o << 1 end) pcall(function() return o >> 1 end)\n"
      "return -o, ~o"},
     {"__concat",
      "local o = setmetatable({}, {__concat = function(x, y) return work(i) end})\n"
      "return o .. 'x', 'x' .. o, 1 .. o"},
     {"__eq",
      "local mt = {__eq = function(x, y) work(i) return true end}\n"
      "local x, y = setmetatable({}, mt), setmetatable({}, mt)\n"
      "return x == y, x ~= y"},
     {"__lt and __le",
      "local mt = {__lt = function(x, y) work(i) return true end,\n"
      "  __le = function(x, y) work(i) return false end}\n"
      "local x, y = setmetatable({}, mt), setmetatable({}, mt)\n"
      "pcall(function() return x < y end) pcall(function() return x > y end)\n"
      "return x <= y, x >= y, x < 1"},
     {"__le falling back to __lt",
      "local mt = {__lt = function(x, y) work(i) return true end}\n"
      "local x, y = setmetatable({}, mt), setmetatable({}, mt)\n"
      "return x <= y, x >= y"},
     {"__call",
      "local o = setmetatable({}, {__call = function(self, x) return work(i) end})\n"
      "local o2 = setmetatable({}, {__call = o})\n"
      "return o(1), o2(1)"},
     {"__tostring from tostring",
      "return tostring(setmetatable({}, {__tostring = function() work(i) return 's' end}))"},
     {"__tostring from print",
      "print(setmetatable({}, {__tostring = function() work(i) return 's' end}), 1, 'x')"},
     {"__tostring from error",
      "error(setmetatable({}, {__tostring = function() work(i) return 's' end}))"},
     {"__tostring which returns a table, from tostring",
      "return tostring(setmetatable({}, {__tostring = function() work(i) return {} end}))"},
     {"error values",
      "pcall(error) pcall(error, nil) pcall(error, {}) pcall(error, 'm', 2)\n"
      "pcall(error, work) pcall(error, 1.5)\n"
      "error({code = work(i)})"},
     {"assert",
      "assert(work(i) == 1, 'no')\n"
      "assert(false, setmetatable({}, {__index = function() return work(i) end}))"},
     {"__pairs",
      "local o = setmetatable({}, {__pairs = function(t) work(i) return next, {1, 2}, nil end})\n"
      "for k, v in pairs(o) do work(i) end"},
     {"__ipairs",
      "local o = setmetatable({}, {__ipairs = function(t) work(i) return ipairs({1, 2}) end})\n"
      "for k, v in ipairs(o) do work(i) end"},
     {"an iterator function",
      "local k = 0\n"
      "for v in function() k = k + 1 if k < 3 then return work(i) end end do work(i) end"},
     {"next and pairs",
      "local t = {1, 2, x = 3}\n"
      "for k, v in next, t do work(i) end\n"
      "for k, v in pairs(t) do if k == 2 then break end end\n"
      "for k, v in ipairs(t) do work(i) end"},
     {"table.sort with a comparison function",
      "local t = {3, 1, 2, 5, 4}\n"
      "table.sort(t, function(x, y) work(i) return x < y end)\n"
      "return t[1]"},
     {"table.sort with __lt",
      "local mt = {__lt = function(x, y) work(i) return false end}\n"
      "local t = {setmetatable({}, mt), setmetatable({}, mt), setmetatable({}, mt)}\n"
      "table.sort(t)"},
     {"string.gsub with a function",
      "return (string.gsub('abc', '%a', function(c) work(i) return c end))"},
     {"string.gsub with a table and __index",
      "local o = setmetatable({}, {__index = function(t, k) work(i) return k end})\n"
      "return (string.gsub('abc', '%a', o))"},
     {"string.gmatch",
      "for w in string.gmatch('a b c', '%a') do work(i) end"},
     {"string.format without metamethods",
      "return string.format('%d %s %5.1f %q %x', work(i), 'x', 1.5, 'q', 255)"},
     {"string.format with a bad argument",
      "work(i)\n"
      "return string.format('%d', 'x')"},
     {"load",
      "W = work\n"
      "local r = load('return W(' .. i .. ')')()\n"
      "return r, load('syntax error'), loadstring('return 1')()"},
     {"require with a preloaded loader",
      "package.loaded.m = nil\n"
      "package.preload.m = function(name) work(i) return {} end\n"
      "return require('m'), require('m')"},
     {"require with a searcher",
      "package.loaded.zz = nil\n"
      "package.searchers = {function(name) work(i)\n"
      "  return function() work(i) return {} end end}\n"
      "return require('zz')"},
     {"require which finds nothing",
      "package.searchers = {function(name) work(i) return 'no' end}\n"
      "return require('nothing')"},
     {"require with metamethods on package.loaded and package.preload",
      "package.loaded.m = nil\n"
      "setmetatable(package.loaded, {__index = function(t, k) burn(2) end,\n"
      "  __newindex = function(t, k, v) work(i) rawset(t, k, v) end})\n"
      "setmetatable(package.preload, {__index = function(t, k) work(i)\n"
      "  return function() return {} end end})\n"
      "local r = require('m')\n"
      "setmetatable(package.loaded, nil) setmetatable(package.preload, nil)\n"
      "return r"},
     {"require with __index on package",
      "package.loaded.m = nil\n"
      "local searchers = package.searchers\n"
      "package.searchers = nil\n"
      "setmetatable(package, {__index = function(t, k) work(i) return searchers end})\n"
      "package.preload.m = function() return work(i) end\n"
      "local ok, r = pcall(require, 'm')\n"
      "setmetatable(package, nil) package.searchers = searchers\n"
      "return r"},
     {"table.unpack with __len",
      "return table.unpack(setmetatable({1, 2}, {__len = function() return work(i) end}))"},
     {"pcall of pcall",
      "return pcall(pcall, work, i), select(2, pcall(work, i)), pcall(pcall, error)"},
     {"__index of strings",
      "getmetatable('').__index = function(s, k) work(i) return string[k] end\n"
      "local r = ('x'):rep(2)\n"
      "getmetatable('').__index = string\n"
      "return r"},
     {"metatable of numbers",
      "debug.setmetatable(0, {__index = function(v, k) return work(i) end,\n"
      "  __call = function(v) return work(i) end})\n"
      "local r = (5).x + (5)()\n"
      "debug.setmetatable(0, nil)\n"
      "return r"},
     {"collectgarbage",
      "local t = {} for k = 1, 5 do t[k] = {k} end\n"
      "collectgarbage() work(i) collectgarbage('collect')\n"
      "return #t"},
     {"closures in a loop",
      "local fs = {}\n"
      "for k = 1, 3 do local up = k fs[k] = function() up = up + work(i) return up end end\n"
      "local s = 0\n"
      "for k = 1, 3 do s = s + (pcall(fs[k]) and 1 or 0) end\n"
      "repeat s = s - 1 until s < 0\n"
      "while true do s = s + 1 if s > 2 then break end end\n"
      "return s"},
     {"varargs",
      "local function v(...) local a, b = ... return select('#', ...), work(a or b) end\n"
      "return v(), v(i), v(i, i, i), table.pack(v(1, 2)).n"}
    ].

%% The functions which read a file.

files_test_() ->
    {setup,
     fun () ->
             Dir = filename:join(os:getenv("TMPDIR", "/tmp"),
                                 "luerl_fuel_oracle_" ++
                                     integer_to_list(erlang:unique_integer([positive]))),
             ok = file:make_dir(Dir),
             ok = file:write_file(filename:join(Dir, "fuelmod.lua"),
                                  <<"local t = {} for k = 1, 2 do t[k] = W(I) end return t\n">>),
             Dir
     end,
     fun (Dir) ->
             _ = file:delete(filename:join(Dir, "fuelmod.lua")),
             _ = file:del_dir(Dir)
     end,
     fun (Dir) ->
             File = filename:join(Dir, "fuelmod.lua"),
             Body = ["W, I = work, i\n"
                     "pcall(dofile, '",File,"')\n"
                     "pcall(loadfile('",File,"'))\n"
                     "package.path = '",Dir,"/?.lua'\n"
                     "package.loaded.fuelmod = nil\n"
                     "return require('fuelmod')"],
             {"dofile, loadfile and require of a file",
              {timeout,60,?_assertEqual([], checked(directed(Body), #{points => all}))}}
     end}.

directed_test_() ->
    [ {Name,{timeout,60,?_assertEqual([], checked(directed(Body), #{points => all}))}} ||
        {Name,Body} <- directed_cases() ].

checked(Code, Opts) ->
    with_oracle(fun () -> report_violations(check(Code, Opts)) end).

%% At most a few of each kind are enough to read.

report_violations(Vs) ->
    lists:append([ lists:sublist([ V || {T1,_,_}=V <- Vs, T1 =:= T ], 2) ||
                     T <- tags(Vs) ]).

%% The regression tests of what the oracle found. In all of them a
%% library function called back into Lua and then failed, or carried
%% on, with the state it had before the call. The fuel the callback
%% used came back with that state, and so did everything else the
%% callback had done.

refund_cases() ->
    [%% string.format turned every error from the conversions into a
     %% bad argument error with the state from before the call.
     {"string.format: an error in __tostring",
      "return string.format('%s', setmetatable({}, {__tostring = function()\n"
      "  work(i) return 's' end}))"},
     {"string.format: a bad argument after a __tostring has run",
      "local o = setmetatable({}, {__tostring = function() burn(5) return 's' end})\n"
      "return work(i), string.format('%s %d', o, 'x')"},
     {"string.format: a __tostring which returns nothing",
      "local o = setmetatable({}, {__tostring = function() burn(5) end})\n"
      "return work(i), string.format('%s', o)"},
     {"string.format: a __tostring which returns a table",
      "local o = setmetatable({}, {__tostring = function() burn(5) return {} end})\n"
      "return work(i), string.format('%s', o)"},
     %% pcall turns the error value into a string, which runs
     %% __tostring, and dropped the state that came back.
     {"pcall: __tostring of strings and a string as the error",
      "getmetatable('').__tostring = function(s) burn(5) return 'S' end\n"
      "work(i)\n"
      "error('boom')"},
     {"pcall: __tostring of numbers and a number as the error",
      "debug.setmetatable(0, {__tostring = function(s) burn(5) return 'N' end})\n"
      "work(i)\n"
      "error(1)"},
     {"pcall: a __tostring which returns a table with a __tostring",
      "local inner = setmetatable({}, {__tostring = function() burn(5) return 's' end})\n"
      "work(i)\n"
      "error(setmetatable({}, {__tostring = function() return inner end}))"}
    ].

refund_test_() ->
    [ {Name,{timeout,60,?_assertEqual([], checked(directed(Body), #{points => all}))}} ||
        {Name,Body} <- refund_cases() ].

%% Running out of fuel in __tostring is an error like the others to
%% string.format, so a loop around it goes on with the fuel it had
%% before the call. This one stops, after the square of its fuel.

format_out_of_fuel_in_tostring_test_() ->
    Code = <<"while true do\n"
             "  pcall(string.format, '%s', setmetatable({}, {__tostring = function()\n"
             "    while true do end end}))\n"
             "end\n">>,
    {timeout,60,
     fun () ->
             Run = with_oracle(fun () -> ok = load(Code), run(1000, ?TIMEOUT) end),
             ?assertEqual([], violations(1000, Run)),
             ?assertMatch(#{outcome := out_of_fuel,dispatches := 1000}, Run)
     end}.

%% What a refund is worth without running out of fuel at all. Each
%% level runs its callback five times and gets back what the callbacks
%% used, so the cost grows with the power of the depth and the fuel
%% used with the depth: 2000 units of fuel pay for nearly a hundred
%% thousand instructions here. With correct accounting this ends with
%% out_of_fuel after exactly 2000.

refund_is_exponential_test_() ->
    Code = <<"local function level(d)\n"
             "  if d == 0 then local x = 0 for i = 1, 10 do x = x + i end return end\n"
             "  for i = 1, 5 do\n"
             "    pcall(string.format, '%s', setmetatable({}, {__tostring = function()\n"
             "      level(d - 1) error('refund') end}))\n"
             "  end\n"
             "end\n"
             "level(4)\n">>,
    {timeout,60,
     fun () ->
             Run = with_oracle(fun () -> ok = load(Code), run(2000, ?TIMEOUT) end),
             ?assertEqual([], violations(2000, Run)),
             ?assertMatch(#{outcome := out_of_fuel,dispatches := 2000}, Run)
     end}.

%% Loops which never reach the emulator, so no fuel stops them: a
%% metatable chain which comes back to itself, and a library function
%% which is its own metamethod. None of them executes an instruction
%% while it spins. They are stopped by limits of their own, how long a
%% metamethod chain is followed and how deep Erlang and Lua may call
%% each other, and must end here.

spin_cases() ->
    [{"__index chain which loops",
      "local t = {} setmetatable(t, {__index = t}) return t.x"},
     {"__index chain which loops over two tables",
      "local a, b = {}, {}\n"
      "setmetatable(a, {__index = b}) setmetatable(b, {__index = a})\n"
      "return a.x"},
     {"__newindex chain which loops",
      "local t = {} setmetatable(t, {__newindex = t}) t.x = 1"},
     {"__call chain which loops",
      "local t = {} setmetatable(t, {__call = t}) return t()"},
     {"__tostring = tostring",
      "return tostring(setmetatable({}, {__tostring = tostring}))"},
     {"__tostring = error",
      "error(setmetatable({}, {__tostring = error}))"},
     {"__call = pcall",
      "return setmetatable({}, {__call = pcall})()"},
     {"__pairs = pairs",
      "return pairs(setmetatable({}, {__pairs = pairs}))"},
     {"__ipairs = ipairs",
      "return ipairs(setmetatable({}, {__ipairs = ipairs}))"},
     {"__len = table.unpack",
      "return table.unpack(setmetatable({}, {__len = table.unpack}))"}
    ].

spin_test_() ->
    [ {Name,
       {timeout,60,
        fun () ->
                Run = with_oracle(
                        fun () ->
                                ok = load(list_to_binary(Code)),
                                run(1000, 300)
                        end),
                %% It hangs, or it dies of the stack it builds.
                ?assertNotMatch(#{outcome := hang}, Run),
                ?assertNotMatch(#{outcome := died}, Run),
                ?assertEqual([], violations(1000, Run))
        end}} || {Name,Code} <- spin_cases() ].

%%
%% The interface functions.
%%
%% The state which comes back from each of them, also in an error,
%% must have paid for what ran.

api_setup() ->
    <<"n = 0\n"
      "function burn(k) local x = 0 for j = 1, k do x = x + j end return x end\n"
      "function work(i) n = n + 1 burn(3) if i == 2 then error('stop') end return i end\n"
      "obj = setmetatable({}, {__index = function(t, k) return work(k) end,\n"
      "  __newindex = function(t, k, v) work(v) end})\n"
      "rawset(obj, 'method', function(self, i) return work(i) end)\n"
      "lazy = setmetatable({}, {__index = function(t, k) work(1) return loop end})\n"
      "function loop(i) for k = 1, 3 do pcall(work, k) end return work(i) end\n">>.

api_cases() ->
    Do = <<"for i = 1, 3 do pcall(work, i) end return work(1)">>,
    Fail = <<"for i = 1, 3 do pcall(work, i) end return work(2)">>,
    [{"do",fun (St) -> luerl:do(Do, St) end},
     {"do which fails",fun (St) -> luerl:do(Fail, St) end},
     {"do_dec",fun (St) -> luerl:do_dec(Do, St) end},
     {"do twice with the same state",
      fun (St0) ->
              case luerl:do(Do, St0) of
                  {ok,_,St1} -> luerl:do(Fail, St1);
                  Error -> Error
              end
      end},
     {"load and call_chunk",
      fun (St0) -> {ok,F,St1} = luerl:load(Do, St0), luerl:call_chunk(F, St1) end},
     {"load and call",
      fun (St0) -> {ok,F,St1} = luerl:load(Fail, St0), luerl:call(F, [], St1) end},
     {"call_function with a path",
      fun (St) -> luerl:call_function([<<"loop">>], [1], St) end},
     {"call_function_enc",fun (St) -> luerl:call_function_enc([loop], [2], St) end},
     {"call_function_dec",fun (St) -> luerl:call_function_dec([loop], [3], St) end},
     %% Looking the function up can fail, and running out of fuel in
     %% __index is one way to fail. call_function/3 must return that
     %% error with its state.
     {"call_function through __index",
      fun (St) -> luerl:call_function_dec([lazy,found], [1], St) end},
     %% Not call_method_dec: it decodes the object before it looks
     %% for the method in it, so it never calls anything.
     {"call_method",
      fun (St0) ->
              {ok,Obj,St1} = luerl:get_table_keys([<<"obj">>], St0),
              luerl:call_method(Obj, <<"method">>, [1], St1)
      end},
     {"call_method which fails",
      fun (St0) ->
              {ok,Obj,St1} = luerl:get_table_keys([<<"obj">>], St0),
              luerl:call_method(Obj, <<"method">>, [2], St1)
      end},
     {"call_method through __index",
      fun (St0) ->
              {ok,Obj,St1} = luerl:get_table_keys([<<"lazy">>], St0),
              luerl:call_method(Obj, <<"found">>, [], St1)
      end},
     {"get_table_keys_dec with __index",
      fun (St) ->
              case luerl:get_table_keys_dec([obj,1], St) of
                  {ok,V,St1} -> {ok,[V],St1};
                  Error -> Error
              end
      end},
     {"get_table_keys_dec with __index which fails",
      fun (St) ->
              case luerl:get_table_keys_dec([obj,2], St) of
                  {ok,V,St1} -> {ok,[V],St1};
                  Error -> Error
              end
      end},
     {"set_table_keys_dec with __newindex",
      fun (St) ->
              case luerl:set_table_keys_dec([obj,x], 1, St) of
                  {ok,St1} -> {ok,[],St1};
                  Error -> Error
              end
      end},
     {"set_table_keys_dec with __newindex which fails",
      fun (St) ->
              case luerl:set_table_keys_dec([obj,x], 2, St) of
                  {ok,St1} -> {ok,[],St1};
                  Error -> Error
              end
      end},
     {"luerl_sandbox:run",
      %% The sandbox gives a run fuel of its own unless told not to.
      fun (St) -> luerl_sandbox:run(Do, #{max_time => 5000,max_fuel => none}, St) end},
     {"luerl_old:do",fun (St) -> luerl_old:do(Do, St) end},
     {"luerl_old:do which fails",fun (St) -> luerl_old:do(Fail, St) end},
     {"luerl_old:call_function",fun (St) -> luerl_old:call_function([loop], [1], St) end},
     {"luerl_old:call_method",
      fun (St) -> luerl_old:call_method([obj,method], [1], St) end},
     {"'Elixir.Luerl':do",fun (St) -> 'Elixir.Luerl':do(St, Do) end},
     {"a host function which calls back with call_function",
      host_case(fun ([F|As], St0) ->
                        case luerl:call_function(F, As, St0) of
                            {ok,Ret,St1} -> {Ret,St1};
                            {lua_error,_,_}=Error -> Error
                        end
                end)},
     {"a host function which calls back with luerl_emul:functioncall",
      host_case(fun ([F|As], St0) -> luerl_emul:functioncall(F, As, St0) end)},
     {"a host function which calls back with do",
      host_case(fun (_, St0) ->
                        case luerl:do(Fail, St0) of
                            {ok,Ret,St1} -> {Ret,St1};
                            {lua_error,_,_}=Error -> Error
                        end
                end)}
    ].

host_case(Host) ->
    fun (St0) ->
            {ok,St1} = luerl:set_table_keys_dec([host], Host, St0),
            luerl:do(<<"local r = 0\n"
                       "for i = 1, 3 do r = r + (pcall(host, work, i) and 1 or 10) end\n"
                       "return r, host(work, 3)">>, St1)
    end.

api_test_() ->
    [ {Name,
       {timeout,60,
        fun () ->
                Exec = fun (N) ->
                               fun (St0) ->
                                       {ok,_,St1} = luerl:do(api_setup(), St0),
                                       mark(), %Do not count the setup
                                       Call(luerl:set_fuel(N, St1))
                               end
                       end,
                Vs = with_oracle(
                       fun () ->
                               RunFun = fun (N) -> measure({exec,Exec(N)}, ?TIMEOUT) end,
                               report_violations(check_runs(RunFun, #{points => 25}))
                       end),
                ?assertEqual([], Vs)
        end}} || {Name,Call} <- api_cases() ].

%% Fuel survives a garbage collection, and a state keeps counting
%% from one call to the next.

gc_keeps_fuel_test() ->
    St0 = luerl:set_fuel(1000, luerl:init()),
    ?assertEqual(1000, luerl:get_fuel(luerl:gc(St0))),
    {ok,_,St1} = luerl:do(<<"collectgarbage() return 1">>, St0),
    {ok,_,St2} = luerl:do(<<"collectgarbage() return 1">>, luerl:gc(St1)),
    ?assertEqual(2 * (1000 - luerl:get_fuel(St1)), 1000 - luerl:get_fuel(St2)).

%%
%% Random programs.
%%

%% Without the constructs which once did not hold.

random_safe_test_() ->
    {timeout,36000,fun () -> random(safe) end}.

%% With them.

random_all_test_() ->
    Feats = case os:getenv("LUERL_FUEL_FEATURES") of
                false -> all;
                Fs -> list_to_atom(Fs)
            end,
    {timeout,36000,fun () -> random(Feats) end}.

random(Feats) ->
    Count = env_int("LUERL_FUEL_HUNT", 40),
    Seeds = case os:getenv("LUERL_FUEL_SEEDS") of
                false -> [1,2,3];
                Ss -> [ list_to_integer(S) || S <- string:tokens(Ss, ", ") ]
            end,
    Found = [ {Seed,I,Tags} ||
                Seed <- Seeds,
                #{violations := Vs}=Res <- [hunt(Count, Seed, Feats)],
                ok =:= report(Res),
                {I,Tags,_,_} <- Vs ],
    ?assertEqual([], Found).

env_int(Name, Default) ->
    case os:getenv(Name) of
        false -> Default;
        Val -> list_to_integer(Val)
    end.

%% hunt(Count, Seed, Features) -> Result.
%% hunt(Count, Seed, Features, Options) -> Result.
%%  Check Count programs of Seed. The programs which break something
%%  are shrunk, the first few of each kind, and returned with their
%%  violations. Options are those of check/2 and
%%
%%    from      the number of the first program
%%    shrinks   how many programs of one kind to shrink
%%    progress  print a line every so many programs

hunt(Count, Seed, Feats) -> hunt(Count, Seed, Feats, #{}).

hunt(Count, Seed, Feats, Opts) ->
    put({?MODULE,runs}, 0),
    From = maps:get(from, Opts, 1),
    T0 = erlang:monotonic_time(millisecond),
    Acc0 = #{seed => Seed,features => Feats,programs => 0,outcomes => #{},
             cost => 0,tags => #{},violations => []},
    Acc1 = with_oracle(
             fun () ->
                     lists:foldl(fun (I, Acc) -> hunt_one(I, Seed, Feats, Opts, Acc) end,
                                 Acc0, lists:seq(From, From + Count - 1))
             end),
    Acc1#{runs => counter(runs),
          msecs => erlang:monotonic_time(millisecond) - T0,
          violations := lists:reverse(maps:get(violations, Acc1))}.

hunt_one(I, Seed, Feats, Opts, Acc0) ->
    Ast = luerl_fuel_oracle_gen:program({Seed,I}, Feats),
    Vs = check(luerl_fuel_oracle_gen:render(Ast), Opts),
    #{outcome := O,dispatches := D} = reference(Vs),
    Acc1 = Acc0#{programs := maps:get(programs, Acc0) + 1,
                 cost := maps:get(cost, Acc0) + D,
                 outcomes := maps:update_with(O, fun (N) -> N + 1 end, 1,
                                              maps:get(outcomes, Acc0))},
    case maps:get(progress, Opts, 0) of
        P when P > 0, I rem P =:= 0 ->
            io:format(user, "seed ~w program ~w: ~w runs, ~w~n",
                      [Seed,I,counter(runs),maps:get(tags, Acc1)]);
        _ -> ok
    end,
    case tags(Vs) of
        [] -> Acc1;
        Tags ->
            %% Shrink the first few of each kind only.
            Seen = maps:get(Tags, maps:get(tags, Acc1), 0),
            Acc2 = Acc1#{tags := maps:put(Tags, Seen + 1, maps:get(tags, Acc1))},
            case Seen < maps:get(shrinks, Opts, 3) of
                true ->
                    Small = case Tags of
                                [invalid_program] -> Ast; %The generator's fault
                                [Tag|_] -> shrink(Ast, Tag, Opts)
                            end,
                    Code = luerl_fuel_oracle_gen:render(Small),
                    Vs1 = report_violations(check(Code, Opts#{points => 60})),
                    V = {I,Tags,Code,Vs1},
                    Acc2#{violations := [V|maps:get(violations, Acc2)]};
                false -> Acc2
            end
    end.

reference([{invalid_program,_,_}|_]) -> #{outcome => invalid_program,dispatches => 0};
reference(_) -> get({?MODULE,reference}).

shrink(Ast, Tag, Opts) ->
    Pred = fun (Ast1) ->
                   Vs = check(luerl_fuel_oracle_gen:render(Ast1),
                              Opts#{points => 40,timeout => 2000}),
                   lists:member(Tag, tags(Vs))
           end,
    luerl_fuel_oracle_gen:shrink(Ast, Pred, 400).

%% report(Result) -> ok.

report(#{seed := Seed,features := Feats,programs := Ps,runs := Runs,
         outcomes := Os,cost := Cost,tags := Tags,violations := Vs,msecs := Ms}) ->
    io:format(user, "~nfuel oracle: seed ~w, features ~w: ~w programs, ~w runs, ~w msecs~n"
              "  reference runs ended ~w, ~w dispatches each on average~n"
              "  programs with violations, by kind: ~w~n",
              [Seed,Feats,Ps,Runs,Ms,maps:to_list(Os),Cost div max(Ps, 1),
               maps:to_list(Tags)]),
    lists:foreach(fun ({I,Ts,Code,Vs1}) ->
                          io:format(user, "~n-- seed ~w program ~w: ~w, shrunk to:~n~s~p~n",
                                    [Seed,I,Ts,Code,Vs1])
                  end, Vs),
    ok.
