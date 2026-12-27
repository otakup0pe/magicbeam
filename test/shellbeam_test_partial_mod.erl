%% Callback module whose arg_completions/1 has no fallback clause, so an
%% unknown argument type raises a function_clause.
-module(shellbeam_test_partial_mod).
-export([commands/0, arg_completions/1]).

commands() ->
    [{["pick", {"colour", colour}], "Pick a colour", noop},
     {["boom", {"fuse", fuse}], "Fault while completing", noop},
     {["deep", {"well", well}], "Fault one frame down", noop}].

arg_completions(colour) ->
    ["amber", "azure"];
arg_completions(fuse) ->
    erlang:error(deliberate_completion_fault);
arg_completions(well) ->
    lookup(unknown).

lookup(known) ->
    ["known"].
