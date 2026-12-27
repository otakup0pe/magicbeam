-module(shellbeam_output_test).

-include_lib("eunit/include/eunit.hrl").

%% Long enough that a shell which is going to stop has stopped.
-define(SETTLE, 2000).

a_dead_device_stops_the_shell_test() ->
    ?assertMatch(
        {died, normal},
        with_srv(fun() ->
            in_session(fun() -> shellbeam:normal_out("hello", []) end)
        end)).

a_dead_device_stops_the_shell_on_the_error_path_test() ->
    ?assertMatch(
        {died, normal},
        with_srv(fun() ->
            in_session(fun() -> shellbeam:error_out("hello", []) end)
        end)).

a_format_mismatch_is_reported_and_survived_test() ->
    {Result, Errors} =
        with_srv(fun() ->
            {Outcome, Events} =
                magicbeam_test_logger:capture(
                    fun() ->
                        shellbeam:normal_out(mismatched_format(), [one])
                    end),
            {Outcome, magicbeam_test_logger:errors(Events)}
        end),
    ?assertEqual(ok, Result),
    ?assertEqual(1, length(Errors)),
    [Reported] = Errors,
    ?assert(contains(Reported, "bad format string")),
    %% The stacktrace is what says where the bad string came from.
    ?assert(contains(Reported, "shellbeam")).

a_good_format_still_prints_test() ->
    ?assertMatch(
        {completed, ok},
        with_srv(fun() ->
            in_live_session(fun() -> shellbeam:normal_out("plain ~p", [text]) end)
        end)).

%% Built at run time so the compiler cannot see the mismatch and warn.
mismatched_format() ->
    lists:append(["~p", " and ", "~p"]).

contains(Haystack, Needle) ->
    string:find(Haystack, Needle) =/= nomatch.

%% colour/2 reads configuration through magicbeam_srv, so it has to be up.
with_srv(Body) ->
    {ok, Pid} = magicbeam_srv:start_link(),
    try Body()
    after
        ok = gen_server:stop(Pid)
    end.

%% Body runs with a group leader that has already exited, which is what a
%% shell looks like after its channel closed.
in_session(Body) ->
    run_isolated(fun() ->
        Device = spawn(fun() -> receive stop -> ok end end),
        Monitor = erlang:monitor(process, Device),
        true = erlang:group_leader(Device, self()),
        Device ! stop,
        receive {'DOWN', Monitor, process, Device, _} -> ok end,
        Body()
    end).

in_live_session(Body) ->
    run_isolated(Body).

run_isolated(Body) ->
    Parent = self(),
    Tag = make_ref(),
    {Pid, Monitor} =
        spawn_monitor(fun() -> Parent ! {Tag, Body()} end),
    receive
        {Tag, Result} ->
            true = erlang:demonitor(Monitor, [flush]),
            {completed, Result};
        {'DOWN', Monitor, process, Pid, Reason} ->
            {died, Reason}
    after ?SETTLE ->
        true = exit(Pid, kill),
        still_running
    end.
