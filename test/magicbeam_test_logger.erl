%% Logger handler that forwards events to a collecting process, so a test
%% can assert on what was logged.
-module(magicbeam_test_logger).

-export([log/2, capture/1, warnings/1, errors/1, render/1]).

log(LogEvent, #{config := #{pid := Pid}}) ->
    Pid ! {log_event, LogEvent},
    ok.

%% The handler runs in whichever process logged and sends before that
%% process reports its result, so every event has arrived once Body returns.
capture(Body) ->
    ok = logger:add_handler(
        ?MODULE, ?MODULE, #{level => all, config => #{pid => self()}}),
    try
        Result = Body(),
        {Result, collect([])}
    after
        ok = logger:remove_handler(?MODULE)
    end.

warnings(Events) ->
    [render(Event) || #{level := warning} = Event <- Events].

errors(Events) ->
    [render(Event) || #{level := error} = Event <- Events].

render(#{msg := {report, Report}}) ->
    lists:flatten(io_lib:format("~p", [Report]));
render(#{msg := {string, String}}) ->
    unicode:characters_to_list(String);
render(#{msg := {Format, Args}}) ->
    lists:flatten(io_lib:format(Format, Args)).

collect(Acc) ->
    receive
        {log_event, Event} -> collect([Event | Acc])
    after 0 ->
        lists:reverse(Acc)
    end.
