-module(hotbeam_hotload_test).

-include_lib("eunit/include/eunit.hrl").

a_module_without_the_hook_is_silent_test() ->
    {Result, Warnings} = run_hotload(?MODULE, ok),
    ?assertEqual(ok, Result),
    ?assertEqual([], Warnings).

an_ok_hook_is_silent_test() ->
    {Result, Warnings} = run_hotload(hook(), ok),
    ?assertEqual(ok, Result),
    ?assertEqual([], Warnings).

a_non_ok_return_warns_test() ->
    {Result, Warnings} = run_hotload(hook(), unhappy),
    ?assertEqual(ok, Result),
    ?assertEqual(1, length(Warnings)),
    [Warning] = Warnings,
    ?assert(contains(Warning, "hotbeam_test_hook")).

a_crashing_hook_does_not_take_hotbeam_down_test() ->
    {Result, Warnings} = run_hotload(hook(), crash),
    ?assertEqual(ok, Result),
    ?assertEqual(1, length(Warnings)),
    [Warning] = Warnings,
    ?assert(contains(Warning, "hotbeam_test_hook")),
    ?assert(contains(Warning, "deliberate_hotload_fault")),
    ?assert(contains(Warning, "hotload")).

a_blocking_hook_is_given_up_on_test() ->
    {Result, Warnings} = run_hotload(hook(), block),
    ?assertEqual(ok, Result),
    ?assertEqual(1, length(Warnings)),
    [Warning] = Warnings,
    ?assert(contains(Warning, "hotbeam_test_hook")).

%%--------------------------------------------------------------------
%% Helpers
%%--------------------------------------------------------------------

%% function_exported/3 answers false for a module that is not loaded yet.
hook() ->
    {module, Mod} = code:ensure_loaded(hotbeam_test_hook),
    Mod.

%% hotbeam reads its timeout through magicbeam_srv, so that has to be up.
run_hotload(Mod, Behaviour) ->
    {ok, Srv} = magicbeam_srv:start_link(),
    ok = application:set_env(magicbeam, test_hotload, Behaviour),
    ok = application:set_env(magicbeam, hotbeam_hotload_timeout, 250),
    try
        {Result, Events} =
            magicbeam_test_logger:capture(
                fun() -> hotbeam:hotload_callback(Mod) end),
        {Result, magicbeam_test_logger:warnings(Events)}
    after
        ok = application:unset_env(magicbeam, test_hotload),
        ok = application:unset_env(magicbeam, hotbeam_hotload_timeout),
        ok = gen_server:stop(Srv)
    end.

contains(Haystack, Needle) ->
    string:find(Haystack, Needle) =/= nomatch.
