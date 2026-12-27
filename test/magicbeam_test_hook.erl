%% Callback hook for magicbeam_srv_test, with a switchable terminate/1.
-module(magicbeam_test_hook).
-behaviour(magicbeam).

-export([init/0, config/3, terminate/1, event/2]).

init() -> {ok, []}.

config(_Key, _Default, _State) -> undefined.

event(_Event, State) -> {ok, State}.

terminate(_State) ->
    case application:get_env(magicbeam, test_hook_terminate, ok) of
        ok -> ok;
        crash -> erlang:error(deliberate_hook_fault)
    end.
