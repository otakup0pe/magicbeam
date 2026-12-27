%% @author Jonathan Freedman
%% @copyright (c) 2012 ExactTarget, 2013-2026 Jonathan Freedman
%% @private
-module(magicbeam_app).
-author('jonafree@gmail.com').
-export([start/2, stop/1, rpc_start/1, rpc_stop/0, restart_ssh/0]).

-ifdef(TEST).
-export([shell_fun/0]).
-endif.

-include("magicbeam.hrl").

-record(state, {ssh}).

rpc_start(AppSpec) ->
    ok = application:load(AppSpec),
    case magicbeam_util:start_deps() of
        ok -> ok = application:start(magicbeam);
        {error, _} = E -> E
    end.

rpc_stop() ->
    application:stop(magicbeam),
    application:unload(magicbeam),
    ok.

stop(#state{ssh = PID}) when is_pid(PID) ->
    ssh:stop_daemon(PID),
    ok;
stop(_) -> ok.

start(_Type, _Args) ->
    {ok, SupPid} = magicbeam_sup:start_link(),
    {ok, SupPid, case magicbeam_util:appenv(ssh, false) of
                     false -> #state{};
                     true -> start_ssh()
                 end}.

start_ssh() ->
    SshPath = ?SSH_PATH,
    case SshPath of
        undefined ->
            ?error("ssh path is undefined, cannot start ssh daemon", []),
            #state{};
        _ ->
            ShellFun = shell_fun(),
            case ssh:daemon(?SSH_PORT, [
                                        {key_cb, {shellbeam_keys, [{key_dir, SshPath}]}},
                                        {user_dir, SshPath},
                                        {preferred_algorithms, [{public_key, ['ssh-ed25519']}]},
                                        {nodelay, true},
                                        {connectfun,
                                         fun shellbeam_keys:connectfun/3},
                                        {disconnectfun,
                                         fun shellbeam_keys:disconnectfun/1},
                                        {shell, ShellFun}
                                       ]) of
                {ok, Pid} ->
                    application:set_env(magicbeam, ssh_daemon, Pid),
                    ?info("ssh daemon started on port ~p", [?SSH_PORT]),
                    #state{ssh = Pid};
                {error, Reason} ->
                    ?error("ssh daemon failed to start: ~p", [Reason]),
                    #state{}
            end
    end.

%% Build the SSH shell function. shell_session_mfa takes precedence and is
%% applied as Module:Function(Args ++ [Session]); shell_mfa gets only its
%% configured arguments. With neither set, SHELLBEAM_MODULES and
%% SHELLBEAM_PROMPT are used, with Session in the start_shell/3 options.
shell_fun() ->
    case {mfa_appenv(shell_session_mfa), mfa_appenv(shell_mfa)} of
        {{M, F, A}, _} ->
            fun(User, PeerAddr) ->
                Session = session(User, PeerAddr),
                spawn(fun() -> apply(M, F, A ++ [Session]) end)
            end;
        {undefined, {M, F, A}} ->
            fun(_, _) -> spawn(fun() -> apply(M, F, A) end) end;
        {undefined, undefined} ->
            fun(User, PeerAddr) ->
                Session = session(User, PeerAddr),
                spawn(fun() ->
                    shellbeam:start_shell(
                        ?SHELLBEAM_MODULES, ?SHELLBEAM_PROMPT,
                        #{session => Session})
                end)
            end
    end.

%% The fingerprint is taken, not read, so no row outlives its shell.
session(User, PeerAddr) ->
    #{user => User,
      peer => PeerAddr,
      key_fingerprint => shellbeam_keys:take_fingerprint(User, PeerAddr)}.

mfa_appenv(Key) ->
    case magicbeam_util:appenv(Key, undefined) of
        undefined ->
            undefined;
        {M, F, A} = MFA when is_atom(M), is_atom(F), is_list(A) ->
            MFA;
        Malformed ->
            ?error("ignoring malformed ~p: ~p", [Key, Malformed]),
            undefined
    end.

restart_ssh() ->
    case application:get_env(magicbeam, ssh_daemon) of
        {ok, OldPid} when is_pid(OldPid) ->
            ssh:stop_daemon(OldPid),
            application:unset_env(magicbeam, ssh_daemon),
            ?info("stopped ssh daemon ~p", [OldPid]);
        _ ->
            ok
    end,
    case start_ssh() of
        #state{ssh = Pid} when is_pid(Pid) ->
            {ok, Pid};
        #state{} ->
            {error, "ssh daemon failed to restart"}
    end.

