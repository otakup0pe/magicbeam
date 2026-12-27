%% @author Jonathan Freedman
%% @copyright (c) 2012 ExactTarget, 2013-2026 Jonathan Freedman
%% @private
-module(magicbeam_sup).
-author('jonafree@gmail.com').

-behaviour(supervisor).

-export([start_link/0, init/1]).

start_link() -> supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    %% Owned here so the table outlives the restartable SSH daemon and
    %% every connection process that writes to it.
    ok = shellbeam_keys:create_table(),
    {ok, {{one_for_one, 3, 10}, [
        {magicbeam_srv, {magicbeam_srv, start_link, []}, permanent, 10000, worker, [gen_server]},
        {thunderbeam, {thunderbeam, start_link, []}, permanent, 2000, worker, [gen_server]},
        {hotbeam, {hotbeam, start_link, []}, permanent, 2000, worker, [gen_server]}
    ]}}.
