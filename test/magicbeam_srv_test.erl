-module(magicbeam_srv_test).

-include_lib("eunit/include/eunit.hrl").

a_hook_terminate_runs_on_shutdown_test() ->
    with_hook(ok, fun(Pid) -> ?assertEqual(ok, gen_server:stop(Pid)) end).

%% The shutdown catch covers an unloaded hook module, not a faulting hook.
a_hook_terminate_fault_is_not_swallowed_test() ->
    with_hook(crash, fun(Pid) ->
        ?assertExit({deliberate_hook_fault, _}, gen_server:stop(Pid))
    end).

with_hook(TerminateBehaviour, Body) ->
    Trapping = erlang:process_flag(trap_exit, true),
    ok = application:set_env(magicbeam, callback, magicbeam_test_hook),
    ok = application:set_env(
        magicbeam, test_hook_terminate, TerminateBehaviour),
    {ok, Pid} = magicbeam_srv:start_link(),
    try Body(Pid)
    after
        ok = application:unset_env(magicbeam, callback),
        ok = application:unset_env(magicbeam, test_hook_terminate),
        true = erlang:process_flag(trap_exit, Trapping)
    end.
