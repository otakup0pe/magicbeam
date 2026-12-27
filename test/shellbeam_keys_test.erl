-module(shellbeam_keys_test).

-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

%%--------------------------------------------------------------------
%% authorized_keys handling
%%--------------------------------------------------------------------

authorizes_a_listed_key_test() ->
    with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        write_authorized_keys(Dir, [PubA]),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

rejects_an_unlisted_key_test() ->
    with_keys(fun(#{dir := Dir, public_a := PubA, public_b := PubB} = Ctx) ->
        write_authorized_keys(Dir, [PubA]),
        ?assertNot(shellbeam_keys:is_auth_key(PubB, "u", opts(Ctx)))
    end).

rejects_a_missing_file_test() ->
    with_keys(fun(#{public_a := PubA} = Ctx) ->
        ?assertNot(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

%% ssh_file:decode/2 drops these lines rather than raising.
rejects_text_that_is_not_a_key_test() ->
    assert_rejected(<<"this is not an authorized_keys file\n">>).

rejects_an_unparseable_binary_test() ->
    assert_rejected(<<0, 1, 2, 3, 255>>).

%% The remaining shapes each make OTP's decoder raise.
rejects_a_truncated_key_test() ->
    with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        Encoded = encode_authorized_keys([PubA]),
        Half = binary:part(Encoded, 0, byte_size(Encoded) div 2),
        ok = write_file(Dir, <<Half/binary, "\n">>),
        ?assertNot(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

rejects_a_non_base64_payload_test() ->
    assert_rejected(<<"ssh-ed25519 AA", 0, "AA comment\n">>).

rejects_an_empty_payload_test() ->
    assert_rejected(<<"ssh-ed25519 ", (base64:encode(<<>>))/binary, " c\n">>).

rejects_a_payload_that_is_not_a_key_test() ->
    assert_rejected(
        <<"ssh-ed25519 ", (base64:encode(<<"garbage">>))/binary, " c\n">>).

rejects_an_unsupported_key_type_test() ->
    Blob = ssh_wire(<<"ssh-dss">>, <<0:32>>),
    assert_rejected(
        <<"ssh-dss ", (base64:encode(Blob))/binary, " c\n">>).

authorizes_a_valid_key_beside_an_unsupported_one_test() ->
    with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        ok = write_file(
            Dir,
            <<(security_key_line())/binary,
              (encode_authorized_keys([PubA]))/binary>>),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

authorizes_a_valid_key_beside_a_bad_base64_line_test() ->
    with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        ok = write_file(
            Dir,
            <<"ssh-ed25519 AA", 0, "AA broken\n",
              (encode_authorized_keys([PubA]))/binary>>),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

a_file_of_only_bad_lines_authorizes_nothing_test() ->
    with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        ok = write_file(
            Dir,
            <<"ssh-ed25519 AA", 0, "AA broken\n",
              (security_key_line())/binary,
              "ssh-ed25519 AAAA\n">>),
        ?assertNot(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

warns_once_per_bad_line_without_key_material_test() ->
    {{Authorized, Good}, Warnings} =
        capture_warnings(
            fun() ->
                with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
                    Encoded = encode_authorized_keys([PubA]),
                    ok = write_file(
                        Dir,
                        <<"ssh-ed25519 AA", 0, "AA broken\n",
                          Encoded/binary,
                          (security_key_line())/binary>>),
                    {shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)),
                     Encoded}
                end)
            end),
    ?assert(Authorized),
    ?assertEqual(2, length(Warnings)),
    ?assert(lists:any(fun(W) -> contains(W, "line 1 ") end, Warnings)),
    ?assert(lists:any(fun(W) -> contains(W, "line 3 ") end, Warnings)),
    lists:foreach(
        fun(Warning) ->
            %% No algorithm name and no payload: nothing off the line.
            ?assertNot(contains(Warning, "ssh-")),
            ?assertNot(contains(Warning, "sk-")),
            ?assertNot(contains(Warning, binary_to_list(Good)))
        end,
        Warnings).

%% The catch wraps only the decode call, not the caller's own arguments.
a_code_fault_is_not_swallowed_test() ->
    with_keys(fun(#{public_a := PubA}) ->
        ?assertError(
            function_clause,
            shellbeam_keys:is_auth_key(PubA, "u", not_a_proplist))
    end).

%%--------------------------------------------------------------------
%% Fingerprint hand-off
%%--------------------------------------------------------------------

publishes_the_matched_key_fingerprint_test() ->
    with_table(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        write_authorized_keys(Dir, [PubA]),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx))),
        ok = shellbeam_keys:connectfun("u", peer(), "publickey"),
        ?assertEqual(
            fingerprint(PubA),
            shellbeam_keys:take_fingerprint("u", peer()))
    end).

%% is_auth_key/3 also runs for the client's unsigned probe, so the last
%% match -- the signed one -- is what connectfun/3 publishes.
last_verified_key_wins_test() ->
    with_table(fun(#{dir := Dir, public_a := PubA, public_b := PubB} = Ctx) ->
        write_authorized_keys(Dir, [PubA, PubB]),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx))),
        ?assert(shellbeam_keys:is_auth_key(PubB, "u", opts(Ctx))),
        ok = shellbeam_keys:connectfun("u", peer(), "publickey"),
        ?assertEqual(
            fingerprint(PubB),
            shellbeam_keys:take_fingerprint("u", peer()))
    end).

a_rejected_offer_publishes_nothing_test() ->
    with_table(fun(#{dir := Dir, public_a := PubA, public_b := PubB} = Ctx) ->
        write_authorized_keys(Dir, [PubB]),
        ?assertNot(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx))),
        ok = shellbeam_keys:connectfun("u", peer(), "publickey"),
        ?assertEqual(
            undefined, shellbeam_keys:take_fingerprint("u", peer()))
    end).

other_auth_methods_publish_nothing_test() ->
    with_table(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        write_authorized_keys(Dir, [PubA]),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx))),
        ok = shellbeam_keys:connectfun("u", peer(), "password"),
        ?assertEqual(
            undefined, shellbeam_keys:take_fingerprint("u", peer()))
    end).

taking_a_fingerprint_removes_the_row_test() ->
    with_table(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        write_authorized_keys(Dir, [PubA]),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx))),
        ok = shellbeam_keys:connectfun("u", peer(), "publickey"),
        _ = shellbeam_keys:take_fingerprint("u", peer()),
        ?assertEqual(0, ets:info(shellbeam_keys:fingerprint_table(), size)),
        ?assertEqual(
            undefined, shellbeam_keys:take_fingerprint("u", peer()))
    end).

disconnecting_removes_an_untaken_row_test() ->
    with_table(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        write_authorized_keys(Dir, [PubA]),
        ?assert(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx))),
        ok = shellbeam_keys:connectfun("u", peer(), "publickey"),
        ?assertEqual(1, ets:info(shellbeam_keys:fingerprint_table(), size)),
        ok = shellbeam_keys:disconnectfun(normal),
        ?assertEqual(0, ets:info(shellbeam_keys:fingerprint_table(), size))
    end).

disconnecting_without_a_row_is_harmless_test() ->
    with_table(fun(_Ctx) ->
        ok = shellbeam_keys:disconnectfun(normal),
        ?assertEqual(0, ets:info(shellbeam_keys:fingerprint_table(), size))
    end).

%%--------------------------------------------------------------------
%% Helpers
%%--------------------------------------------------------------------

assert_rejected(Content) ->
    with_keys(fun(#{dir := Dir, public_a := PubA} = Ctx) ->
        ok = write_file(Dir, Content),
        ?assertNot(shellbeam_keys:is_auth_key(PubA, "u", opts(Ctx)))
    end).

with_keys(Body) ->
    Ctx = setup(),
    try in_isolation(fun() -> Body(Ctx) end)
    after
        cleanup(Ctx)
    end.

%% The key callback keeps its state in the connection process dictionary,
%% so each case needs a fresh process or a fingerprint leaks into the next.
in_isolation(Body) ->
    Parent = self(),
    Tag = make_ref(),
    {Pid, Monitor} = spawn_monitor(fun() -> Parent ! {Tag, Body()} end),
    receive
        {Tag, Result} ->
            true = erlang:demonitor(Monitor, [flush]),
            Result;
        {'DOWN', Monitor, process, Pid, Reason} ->
            exit(Reason)
    end.

with_table(Body) ->
    ok = shellbeam_keys:create_table(),
    try with_keys(Body)
    after
        true = ets:delete(shellbeam_keys:fingerprint_table())
    end.

setup() ->
    Dir = filename:join(
        "/tmp",
        "magicbeam-keys-test-"
            ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = filelib:ensure_dir(filename:join(Dir, ".keep")),
    {_PrivA, PubA} = generate_key(),
    {_PrivB, PubB} = generate_key(),
    #{dir => Dir, public_a => PubA, public_b => PubB}.

cleanup(#{dir := Dir}) ->
    _ = file:delete(filename:join(Dir, "authorized_keys")),
    _ = file:del_dir(Dir),
    ok.

opts(#{dir := Dir}) ->
    [{key_cb_private, [{key_dir, Dir}]}].

peer() ->
    {{127, 0, 0, 1}, 54321}.

fingerprint(PublicKey) ->
    ssh:hostkey_fingerprint(sha256, PublicKey).

generate_key() ->
    {Public, Private} = crypto:generate_key(eddsa, ed25519),
    PrivateKey = #'ECPrivateKey'{
        version = 1,
        parameters = {namedCurve, ?'id-Ed25519'},
        privateKey = Private,
        publicKey = Public
    },
    {PrivateKey, ssh_file:extract_public_key(PrivateKey)}.

encode_authorized_keys(PublicKeys) ->
    ssh_file:encode(
        [{Key, [{comment, "magicbeam-test"}]} || Key <- PublicKeys],
        auth_keys).

write_authorized_keys(Dir, PublicKeys) ->
    ok = write_file(Dir, encode_authorized_keys(PublicKeys)).

write_file(Dir, Content) ->
    file:write_file(filename:join(Dir, "authorized_keys"), Content).

ssh_wire(Name, Rest) ->
    <<(byte_size(Name)):32, Name/binary, Rest/binary>>.

%% A hardware-token key: well formed, and a type OTP cannot decode.
security_key_line() ->
    Name = <<"sk-ssh-ed25519@openssh.com">>,
    Blob = base64:encode(ssh_wire(Name, <<0:32>>)),
    <<Name/binary, " ", Blob/binary, " token\n">>.

contains(Haystack, Needle) ->
    string:find(Haystack, Needle) =/= nomatch.

capture_warnings(Body) ->
    {Result, Events} = magicbeam_test_logger:capture(Body),
    {Result, magicbeam_test_logger:warnings(Events)}.
