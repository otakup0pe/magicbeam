%% Switchable hotload hook for hotbeam_hotload_test.
-module(hotbeam_test_hook).

-export([hotload/0]).

hotload() ->
    case application:get_env(magicbeam, test_hotload, ok) of
        ok -> ok;
        unhappy -> {error, did_not_work};
        crash -> erlang:error(deliberate_hotload_fault);
        block -> timer:sleep(infinity)
    end.
