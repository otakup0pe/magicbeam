%% @author Jonathan Freedman
%% @copyright (c) 2012 ExactTarget, 2013-2026 Jonathan Freedman
%% @doc SSH server key callback module for magicbeam.
%%
%% Implements the ssh_server_key_api behaviour to provide Ed25519
%% host keys generated natively in Erlang, removing the dependency
%% on external ssh-keygen. Keys are optionally persisted to disk
%% for stability across restarts.
%%
%% Also carries the fingerprint of the key that authenticated a connection
%% across to that connection's shell: SSH exposes the accepted key to this
%% callback and nowhere else.
%% @end
-module(shellbeam_keys).
-behaviour(ssh_server_key_api).

-include("magicbeam.hrl").
-include_lib("public_key/include/public_key.hrl").

-export([host_key/2, is_auth_key/3]).
-export([connectfun/3, disconnectfun/1]).
-export([create_table/0, fingerprint_table/0, take_fingerprint/2]).

-define(FINGERPRINT_TABLE, shellbeam_session_keys).
-define(PD_FINGERPRINT, '$shellbeam_verified_fingerprint').
-define(PD_SESSION, '$shellbeam_session').


-type fingerprint() :: string().
-type peer_address() :: {inet:ip_address(), inet:port_number()}.
-type session_key() :: {string(), peer_address()}.

-export_type([fingerprint/0, peer_address/0]).

%% @doc Return the host's Ed25519 private key.
%%
%% Attempts to load a persisted key from KeyDir. If no key exists
%% on disk, generates a new Ed25519 keypair and persists it.
%% The Algorithm argument is honored -- we only serve ed25519.
host_key('ssh-ed25519', Opts) ->
    KeyDir = key_dir(Opts),
    KeyFile = filename:join(KeyDir, "ssh_host_ed25519_key"),
    case load_host_key(KeyFile) of
        {ok, PrivKey} ->
            {ok, PrivKey};
        {error, _} ->
            case generate_and_persist(KeyFile) of
                {ok, PrivKey2} ->
                    ?info("generated new ed25519 host key in ~s", [KeyDir]),
                    {ok, PrivKey2};
                {error, Reason} ->
                    ?error("failed to generate host key: ~p", [Reason]),
                    {error, Reason}
            end
    end;
host_key(_Algorithm, _Opts) ->
    {error, unsupported_algorithm}.

%% @doc Check whether a given public key is authorized for the user.
%%
%% Reads authorized_keys from KeyDir (one key per line, standard
%% OpenSSH format) and checks if the connecting key matches any entry.
%% A match also records the key's fingerprint for connectfun/3.
-spec is_auth_key(public_key:public_key(), string(), ssh:daemon_options()) ->
    boolean().
is_auth_key(PublicKey, User, Opts) ->
    KeyDir = key_dir(Opts),
    AuthFile = filename:join(KeyDir, "authorized_keys"),
    case file:read_file(AuthFile) of
        {ok, Bin} when is_binary(Bin) ->
            authorized(PublicKey, decode_auth_keys(Bin, User));
        {error, Reason} ->
            ?warn("cannot read authorized_keys for ~p: ~p", [User, Reason]),
            false
    end.

%% @doc Publish the fingerprint of the key that authenticated this
%% connection, for the shell to pick up.
%%
%% Runs once the signature has been verified. SSH also calls is_auth_key/3
%% for the client's unsigned "would you accept this key?" probe, so a match
%% there alone does not prove possession of the private key.
-spec connectfun(string(), peer_address(), string()) -> ok.
connectfun(User, PeerAddr, "publickey") ->
    put(?PD_SESSION, {User, PeerAddr}),
    publish({User, PeerAddr}, erase(?PD_FINGERPRINT));
connectfun(_User, _PeerAddr, Method) when Method =/= "publickey" ->
    %% No key was verified, so discard anything a probe left behind.
    _ = erase(?PD_FINGERPRINT),
    ok.

%% @doc Drop this connection's fingerprint.
%%
%% Covers a connection that authenticates and never opens a shell; a shell
%% takes its own row.
-spec disconnectfun(term()) -> ok.
disconnectfun(_Reason) ->
    forget(erase(?PD_SESSION)).

%% @doc Create the table carrying fingerprints from connections to shells.
%%
%% The caller owns the table and must outlive every SSH connection.
-spec create_table() -> ok.
create_table() ->
    ?FINGERPRINT_TABLE =
        ets:new(?FINGERPRINT_TABLE, [named_table, public, set]),
    ok.

-spec fingerprint_table() -> atom().
fingerprint_table() -> ?FINGERPRINT_TABLE.

%% @doc Take the fingerprint recorded for a session, removing it.
%%
%% Returns undefined when the connection did not authenticate with a
%% public key, or when the fingerprint has already been taken.
-spec take_fingerprint(string(), peer_address()) ->
    fingerprint() | undefined.
take_fingerprint(User, PeerAddr) ->
    case ets:whereis(?FINGERPRINT_TABLE) of
        undefined -> undefined;
        Table -> take(Table, {User, PeerAddr})
    end.

%%--------------------------------------------------------------------
%% Internal functions
%%--------------------------------------------------------------------

%% @private Decode authorized_keys one line at a time, so a line OTP cannot
%% decode -- a hardware-token key, typically -- does not lock out the keys
%% around it.
decode_auth_keys(Bin, User) ->
    decode_lines(binary:split(Bin, [<<"\n">>], [global]), 1, User).

%% @private
decode_lines([], _Number, _User) ->
    [];
decode_lines([Line | Rest], Number, User) ->
    decode_line(Line, Number, User) ++ decode_lines(Rest, Number + 1, User).

%% @private ssh_file:decode/2 returns an empty list for a line that is not
%% key-shaped at all, but raises for one that looks like a key and is not
%% one it can decode. Only those raises are caught.
decode_line(Line, Number, User) ->
    try ssh_file:decode(<<Line/binary, "\n">>, auth_keys) of
        Keys when is_list(Keys) -> Keys
    catch
        error:badarg:Stack ->
            undecodable(User, Number, badarg, Stack);
        error:missing_padding:Stack ->
            undecodable(User, Number, missing_padding, Stack);
        error:function_clause:Stack ->
            undecodable(User, Number, function_clause, Stack);
        error:{case_clause, {Type, _}} = Reason:Stack when is_binary(Type) ->
            undecodable(User, Number, Reason, Stack)
    end.

%% @private Those reasons mean a bad line only when raised by the decoders
%% ssh_file:decode/2 delegates to; from anywhere else they are a fault.
undecodable(User, Number, Reason, [{Mod, _, _, _} | _] = Stack) ->
    case Mod of
        base64 -> skipped(User, Number, reason_class(Reason));
        ssh_message -> skipped(User, Number, reason_class(Reason));
        _Other -> erlang:raise(error, Reason, Stack)
    end.

%% @private Only the class is reported: the reason term for an unrecognised
%% key type carries bytes off the line, which do not belong in a log.
reason_class({case_clause, _}) -> case_clause;
reason_class(badarg) -> badarg;
reason_class(missing_padding) -> missing_padding;
reason_class(function_clause) -> function_clause.

%% @private
skipped(User, Number, Class) ->
    ?warn("skipping authorized_keys line ~p for ~p: ~p",
          [Number, User, Class]),
    [].

%% @private
authorized(PublicKey, AuthKeys) ->
    case lists:any(fun({Key, _Attrs}) -> Key == PublicKey end, AuthKeys) of
        true ->
            put(?PD_FINGERPRINT, ssh:hostkey_fingerprint(sha256, PublicKey)),
            true;
        false ->
            false
    end.

%% @private
-spec publish(session_key(), fingerprint() | undefined) -> ok.
publish(_SessionKey, undefined) -> ok;
publish(SessionKey, Fingerprint) when is_list(Fingerprint) ->
    true = ets:insert(?FINGERPRINT_TABLE, {SessionKey, Fingerprint}),
    ok.

%% @private The table goes away with the application, which can happen
%% before the last connection closes.
-spec forget(session_key() | undefined) -> ok.
forget(undefined) -> ok;
forget({User, PeerAddr}) ->
    case ets:whereis(?FINGERPRINT_TABLE) of
        undefined -> ok;
        Table ->
            true = ets:delete(Table, {User, PeerAddr}),
            ok
    end.

%% @private
-spec take(ets:table(), session_key()) -> fingerprint() | undefined.
take(Table, SessionKey) ->
    case ets:take(Table, SessionKey) of
        [{SessionKey, Fingerprint}] -> Fingerprint;
        [] -> undefined
    end.

%% @private Extract key_dir from ssh daemon options.
key_dir(Opts) ->
    Result = case proplists:get_value(key_cb_private, Opts) of
        undefined ->
            proplists:get_value(key_dir, Opts, "/tmp/shellbeam-ssh");
        PrivOpts when is_list(PrivOpts) ->
            proplists:get_value(key_dir, PrivOpts, "/tmp/shellbeam-ssh");
        _ ->
            "/tmp/shellbeam-ssh"
    end,
    Result.

%% @private Load a persisted Ed25519 private key from disk.
%% Stored as an Erlang binary term since ed25519 key tuples
%% do not have a standard PEM encoding in OTP's public_key.
load_host_key(KeyFile) ->
    case file:read_file(KeyFile) of
        {ok, Bin} ->
            try binary_to_term(Bin) of
                #'ECPrivateKey'{} = Key ->
                    {ok, Key};
                {ed_pri, ed25519, _Pub, _Priv} ->
                    ?info("found legacy ed_pri key, regenerating in new format", []),
                    file:delete(KeyFile),
                    {error, legacy_format};
                _Other ->
                    ?warn("unknown key format on disk, regenerating", []),
                    file:delete(KeyFile),
                    {error, unknown_format}
            catch
                %% The file holds something that is not an Erlang term.
                error:badarg ->
                    {error, decode_failed}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @private Generate a new Ed25519 keypair and persist the private key.
generate_and_persist(KeyFile) ->
    try
        {Pub, Priv} = crypto:generate_key(eddsa, ed25519),
        PrivKey = #'ECPrivateKey'{
            version = 1,
            parameters = {namedCurve, ?'id-Ed25519'},
            privateKey = Priv,
            publicKey = Pub
        },
        ok = filelib:ensure_dir(KeyFile),
        ok = file:write_file(KeyFile, term_to_binary(PrivKey)),
        ok = file:change_mode(KeyFile, 8#00600),
        {ok, PrivKey}
    catch
        %% The ok = matches above turn a POSIX error from creating,
        %% writing or chmodding the key file into a badmatch.
        error:{badmatch, {error, Posix}} when is_atom(Posix) ->
            {error, Posix}
    end.
