-module(shellbeam_session_SUITE).

-behaviour(shellbeam).
-behaviour(ssh_client_key_api).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("public_key/include/public_key.hrl").

-export([all/0, init_per_suite/1, end_per_suite/1, init_per_testcase/2]).
-export([fingerprint_reaches_the_shell/1,
         probe_one_key_sign_another/1,
         shell_takes_the_row/1,
         row_is_gone_after_disconnect/1]).
-export([commands/0, start_session_shell/1]).
-export([user_key/2, is_host_key/5, add_host_key/4]).

-define(TIMEOUT, 5000).
-define(USER, "magicbeam-session-ct").

all() ->
    [fingerprint_reaches_the_shell,
     probe_one_key_sign_another,
     shell_takes_the_row,
     row_is_gone_after_disconnect].

init_per_suite(Config) ->
    ok = load_magicbeam(),
    SshDir = filename:join(?config(priv_dir, Config), "ssh"),
    ok = filelib:ensure_dir(filename:join(SshDir, ".keep")),
    {PrivateA, PublicA} = generate_key(),
    {PrivateB, PublicB} = generate_key(),
    ok = file:write_file(
        filename:join(SshDir, "authorized_keys"),
        ssh_file:encode(
            [{PublicA, [{comment, ?USER}]}, {PublicB, [{comment, ?USER}]}],
            auth_keys)),
    ok = application:set_env(magicbeam, ssh, true),
    ok = application:set_env(magicbeam, ssh_port, 0),
    ok = application:set_env(magicbeam, ssh_path, SshDir),
    ok = application:set_env(
        magicbeam, shell_session_mfa, {?MODULE, start_session_shell, []}),
    ok = application:set_env(magicbeam, shellbeam_ansi, false),
    {ok, _Started} = application:ensure_all_started(magicbeam),
    {ok, Daemon} = application:get_env(magicbeam, ssh_daemon),
    {port, Port} = ssh:daemon_info(Daemon, port),
    [{ssh_port, Port},
     {key_a, PrivateA},
     {key_b, PrivateB},
     {fingerprint_a, ssh:hostkey_fingerprint(sha256, PublicA)},
     {fingerprint_b, ssh:hostkey_fingerprint(sha256, PublicB)} | Config].

end_per_suite(_Config) ->
    ok = application:stop(magicbeam),
    lists:foreach(
        fun(Key) -> application:unset_env(magicbeam, Key) end,
        [ssh, ssh_port, ssh_path, shell_session_mfa, shellbeam_ansi]),
    ok.

%% A counters reference has no owning process, so the client's own
%% connection process can bump it.
init_per_testcase(_Case, Config) ->
    ok = await_rows(0, deadline()),
    [{offers, counters:new(1, [])} | Config].

fingerprint_reaches_the_shell(Config) ->
    Connection = connect(Config, key_a, key_a),
    try
        Reported = report_session(Connection),
        assert_contains(
            Reported, <<"user=\"", (list_to_binary(?USER))/binary, "\"">>),
        assert_contains(Reported, <<"peer={{127,0,0,1},">>),
        assert_contains(Reported, fingerprint(Config, fingerprint_a)),
        %% The client probes unsigned before signing, so the key is
        %% offered twice.
        ?assertEqual(2, counters:get(?config(offers, Config), 1))
    after
        ok = ssh:close(Connection)
    end.

%% Only the key the client went on to sign with may be reported; a match
%% during the unsigned probe proves nothing.
probe_one_key_sign_another(Config) ->
    Connection = connect(Config, key_a, key_b),
    try
        Reported = report_session(Connection),
        assert_contains(Reported, fingerprint(Config, fingerprint_b)),
        assert_not_contains(Reported, fingerprint(Config, fingerprint_a)),
        ?assertEqual(2, counters:get(?config(offers, Config), 1))
    after
        ok = ssh:close(Connection)
    end.

shell_takes_the_row(Config) ->
    Connection = connect(Config, key_a, key_a),
    try
        Channel = shell(Connection),
        _ = await_contains(
            Connection, Channel, <<"session 0 > ">>, <<>>, deadline()),
        ?assertEqual(0, rows())
    after
        ok = ssh:close(Connection)
    end.

row_is_gone_after_disconnect(Config) ->
    Connection = connect(Config, key_a, key_a),
    ok = await_rows(1, deadline()),
    ok = ssh:close(Connection),
    ok = await_rows(0, deadline()).

%%--------------------------------------------------------------------
%% Shell under test
%%--------------------------------------------------------------------

start_session_shell(Session) ->
    put(session, Session),
    shellbeam:start_shell([?MODULE], "session", #{banner => "Session test"}).

commands() ->
    [{["session"], "Print the session", fun print_session/0},
     {["quit"], "Exit the shell", fun quit/0}].

print_session() ->
    #{user := User, peer := Peer, key_fingerprint := Fingerprint} =
        get(session),
    {ok, "SESSION user=~p peer=~p fp=~p", [User, Peer, Fingerprint]}.

quit() ->
    {exit, "Goodbye", []}.

%%--------------------------------------------------------------------
%% Client key callback
%%--------------------------------------------------------------------

user_key('ssh-ed25519', Options) ->
    PrivateOptions = proplists:get_value(key_cb_private, Options, []),
    Offers = proplists:get_value(offers, PrivateOptions),
    {Probe, Sign} = proplists:get_value(private_keys, PrivateOptions),
    %% The first offer is the client's unsigned probe; later offers carry a
    %% signature, so handing back different keys separates them server-side.
    Key = case counters:get(Offers, 1) of
              0 -> Probe;
              N when N >= 1 -> Sign
          end,
    ok = counters:add(Offers, 1, 1),
    {ok, Key};
user_key(_Algorithm, _Options) ->
    {error, "unsupported algorithm"}.

is_host_key(_Key, _Host, _Port, _Algorithm, _Options) ->
    true.

add_host_key(_Host, _Port, _Key, _Options) ->
    ok.

%%--------------------------------------------------------------------
%% Helpers
%%--------------------------------------------------------------------

rows() ->
    ets:info(shellbeam_keys:fingerprint_table(), size).

%% The daemon writes and clears rows in its own processes, so the count can
%% settle after the client call that caused it has returned.
await_rows(Expected, Deadline) ->
    case {rows(), erlang:monotonic_time(millisecond) > Deadline} of
        {Expected, _} -> ok;
        {Actual, true} -> ct:fail({expected_rows, Expected, got, Actual});
        {_, false} ->
            timer:sleep(25),
            await_rows(Expected, Deadline)
    end.

fingerprint(Config, Key) ->
    <<"fp=\"", (list_to_binary(?config(Key, Config)))/binary, "\"">>.

report_session(Connection) ->
    Channel = shell(Connection),
    _ = await_contains(
        Connection, Channel, <<"session 0 > ">>, <<>>, deadline()),
    ok = send_keys(Connection, Channel, [<<"session">>, <<"\r">>]),
    Started = await_contains(
        Connection, Channel, <<"SESSION ">>, <<>>, deadline()),
    await_contains(Connection, Channel, <<"\n">>, Started, deadline()).

connect(Config, Probe, Sign) ->
    PrivateKeys = {?config(Probe, Config), ?config(Sign, Config)},
    Options = [
        {user, ?USER},
        {key_cb, {?MODULE, [{private_keys, PrivateKeys},
                            {offers, ?config(offers, Config)}]}},
        {silently_accept_hosts, true},
        {user_interaction, false},
        {preferred_algorithms, [{public_key, ['ssh-ed25519']}]}
    ],
    {ok, Connection} = ssh:connect(
        {127, 0, 0, 1}, ?config(ssh_port, Config), Options, ?TIMEOUT),
    Connection.

shell(Connection) ->
    {ok, Channel} = ssh_connection:session_channel(Connection, ?TIMEOUT),
    success = ssh_connection:ptty_alloc(
        Connection,
        Channel,
        [{term, "xterm"}, {width, 80}, {height, 24}, {pty_opts, []}],
        ?TIMEOUT),
    ok = ssh_connection:shell(Connection, Channel),
    Channel.

load_magicbeam() ->
    case application:load(magicbeam) of
        ok -> ok;
        {error, {already_loaded, magicbeam}} -> ok
    end.

generate_key() ->
    {Public, Private} = crypto:generate_key(eddsa, ed25519),
    PrivateKey = #'ECPrivateKey'{
        version = 1,
        parameters = {namedCurve, ?'id-Ed25519'},
        privateKey = Private,
        publicKey = Public
    },
    {PrivateKey, ssh_file:extract_public_key(PrivateKey)}.

send_keys(Connection, Channel, Keys) ->
    lists:foreach(
        fun(Key) ->
            ok = ssh_connection:send(Connection, Channel, Key, ?TIMEOUT)
        end,
        Keys).

deadline() ->
    erlang:monotonic_time(millisecond) + ?TIMEOUT.

await_contains(Connection, Channel, Needle, Output, Deadline) ->
    case binary:match(Output, Needle) of
        nomatch ->
            Remaining =
                max(1, Deadline - erlang:monotonic_time(millisecond)),
            receive
                {ssh_cm, Connection, {data, Channel, Type, Data}}
                  when Type =:= 0; Type =:= 1 ->
                    await_contains(
                        Connection, Channel, Needle,
                        <<Output/binary, Data/binary>>, Deadline);
                {ssh_cm, Connection, {eof, Channel}} ->
                    ct:fail({eof_waiting_for, Needle, Output});
                {ssh_cm, Connection, {closed, Channel}} ->
                    ct:fail({closed_waiting_for, Needle, Output})
            after Remaining ->
                ct:fail({timeout_waiting_for, Needle, Output})
            end;
        _ ->
            Output
    end.

assert_contains(Output, Needle) ->
    case binary:match(Output, Needle) of
        nomatch -> ct:fail({missing_output, Needle, Output});
        _ -> ok
    end.

assert_not_contains(Output, Needle) ->
    case binary:match(Output, Needle) of
        nomatch -> ok;
        _ -> ct:fail({unexpected_output, Needle, Output})
    end.
