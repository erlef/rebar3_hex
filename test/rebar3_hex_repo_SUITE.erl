-module(rebar3_hex_repo_SUITE).

-compile(export_all).
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

%%%%%%%%%%%%%%%%%%
%%%  CT hooks  %%%
%%%%%%%%%%%%%%%%%%

all() ->
    [{group, format_error}, {group, keys}, {group, changeling}].

groups() ->
    [
     {format_error, [], [
       format_error_unknown_subcommand_test,
       format_error_missing_repo_name_test,
       format_error_missing_url_test,
       format_error_repo_exists_test,
       format_error_repo_not_found_test,
       format_error_invalid_public_key_test,
       format_error_fetch_public_key_failed_status_test,
       format_error_fetch_public_key_failed_reason_test,
       format_error_public_key_mismatch_test,
       format_error_invalid_fingerprint_format_test,
       format_error_fetch_public_key_requires_url_test,
       format_error_cannot_remove_hexpm_test,
       format_error_unknown_test,
       format_error_root_keys_test
     ]},
     {keys, [], [
       add_root_keys_test,
       add_root_keys_default_threshold_test,
       add_root_keys_twice_test,
       add_root_key_not_ecdsa_test,
       add_root_key_missing_file_test,
       add_root_key_with_public_key_test,
       add_root_keys_organization_test,
       add_root_threshold_too_high_test,
       add_root_threshold_without_root_keys_test,
       set_root_threshold_test,
       set_root_keys_keeps_threshold_test,
       set_root_keys_on_hexpm_test,
       set_public_key_disables_root_keys_test,
       show_root_keys_test
     ]},
     {changeling, [], [
       changeling_valid_names_test,
       changeling_valid_package_test,
       changeling_two_of_three_roots_test,
       changeling_one_root_signature_test,
       changeling_revoked_signing_key_test,
       changeling_unlisted_signing_key_test,
       changeling_expired_signing_list_test,
       changeling_expired_freshness_test
     ]}
    ].

%% The changeling group needs a server of https://github.com/hexpm/changeling.
%% Set CHANGELING_URL to its URL, for example http://localhost:4000.
init_per_group(changeling, Config) ->
    case os:getenv("CHANGELING_URL") of
        false ->
            {skip, "CHANGELING_URL is not set"};
        Url ->
            {ok, _} = application:ensure_all_started(inets),
            [{changeling_url, string:trim(Url, trailing, "/")} | Config]
    end;
init_per_group(_Group, Config) ->
    Config.

end_per_group(_Group, _Config) ->
    ok.

init_per_testcase(Tc, Config) ->
    Dir = filename:join(?config(priv_dir, Config), atom_to_list(Tc)),
    ok = filelib:ensure_dir(filename:join(Dir, "dummy")),
    os:putenv("REBAR_GLOBAL_CONFIG_DIR", Dir),
    [{dir, Dir} | Config].

end_per_testcase(_Tc, _Config) ->
    os:unsetenv("REBAR_GLOBAL_CONFIG_DIR"),
    ok.

%%%%%%%%%%%%%%%%%%
%%% Test Cases %%%
%%%%%%%%%%%%%%%%%%

format_error_unknown_subcommand_test(_Config) ->
    Result = rebar3_hex_repo:format_error({unknown_subcommand, "foo"}),
    ?assertEqual("Unknown subcommand: foo", lists:flatten(Result)).

format_error_missing_repo_name_test(_Config) ->
    Result = rebar3_hex_repo:format_error(missing_repo_name),
    ?assertEqual("Missing repository name", Result).

format_error_missing_url_test(_Config) ->
    Result = rebar3_hex_repo:format_error({missing_url, "myrepo"}),
    ?assertEqual("Missing URL for repository: myrepo", lists:flatten(Result)).

format_error_repo_exists_test(_Config) ->
    Result = rebar3_hex_repo:format_error({repo_exists, "myrepo"}),
    ?assertEqual("Repository already exists: myrepo. Use 'hex repo set' to update.",
                 lists:flatten(Result)).

format_error_repo_not_found_test(_Config) ->
    Result = rebar3_hex_repo:format_error({repo_not_found, "myrepo"}),
    ?assertEqual("Repository not found: myrepo", lists:flatten(Result)).

format_error_invalid_public_key_test(_Config) ->
    Result = rebar3_hex_repo:format_error({invalid_public_key, "/path/to/key", enoent}),
    ?assertMatch("Failed to read public key from /path/to/key: " ++ _, lists:flatten(Result)).

format_error_fetch_public_key_failed_status_test(_Config) ->
    Result = rebar3_hex_repo:format_error({fetch_public_key_failed, 404}),
    ?assertEqual("Failed to fetch public key: HTTP 404", lists:flatten(Result)).

format_error_fetch_public_key_failed_reason_test(_Config) ->
    Result = rebar3_hex_repo:format_error({fetch_public_key_failed, timeout}),
    ?assertMatch("Failed to fetch public key: " ++ _, lists:flatten(Result)).

format_error_public_key_mismatch_test(_Config) ->
    Result = rebar3_hex_repo:format_error({public_key_mismatch, "SHA256:expected", "SHA256:actual"}),
    Expected = "Public key fingerprint mismatch!\n  Expected: SHA256:expected\n  Got: SHA256:actual",
    ?assertEqual(Expected, lists:flatten(Result)).

format_error_invalid_fingerprint_format_test(_Config) ->
    Result = rebar3_hex_repo:format_error({invalid_fingerprint_format, "badformat"}),
    ?assertMatch("Invalid fingerprint format: badformat" ++ _, lists:flatten(Result)).

format_error_fetch_public_key_requires_url_test(_Config) ->
    Result = rebar3_hex_repo:format_error(fetch_public_key_requires_url),
    ?assertEqual("Cannot fetch public key: repository URL not set. Use --url or add URL first.", Result).

format_error_cannot_remove_hexpm_test(_Config) ->
    Result = rebar3_hex_repo:format_error(cannot_remove_hexpm),
    ?assertEqual("Cannot remove the default hexpm repository", Result).

format_error_unknown_test(_Config) ->
    Result = rebar3_hex_repo:format_error(unknown_error),
    ?assertEqual("An unknown error was encountered. Run with DIAGNOSTIC=1 for more details.", Result).

format_error_root_keys_test(_Config) ->
    Format = fun(Reason) -> lists:flatten(rebar3_hex_repo:format_error(Reason)) end,
    ?assertEqual("Root key key.pem is not an ECDSA P-256 or P-384 public key in the PEM format",
                 Format({invalid_root_key, "key.pem", not_a_root_key})),
    ?assertEqual("Failed to read root key from key.pem: enoent",
                 Format({invalid_root_key, "key.pem", enoent})),
    ?assertEqual("--root-key cannot be combined with --public-key",
                 Format({root_key_conflict, "root-key", "public-key"})),
    ?assertMatch("An organization repository uses the root keys of its repository." ++ _,
                 Format({root_key_organization, "root-key", <<"myrepo">>})),
    ?assertMatch("--root-threshold needs a repository with root keys." ++ _,
                 Format(root_threshold_requires_root_keys)),
    ?assertMatch("Invalid root threshold: 3" ++ _, Format({invalid_root_threshold, 3, 2})).

%%%%%%%%%%%%%%%%%%
%%% Root keys  %%%
%%%%%%%%%%%%%%%%%%

add_root_keys_test(Config) ->
    {Path1, Pem1} = root_key("root1.pem", secp384r1, Config),
    {Path2, Pem2} = root_key("root2.pem", secp256r1, Config),
    State = run(["add", "myrepo", "https://repo.example.com", "--root-key", Path1,
                 "--root-key", Path2, "--root-threshold", "2"]),
    ?assertMatch(#{repo_url := <<"https://repo.example.com">>,
                   repo_root_keys := [Pem1, Pem2],
                   repo_root_threshold := 2,
                   repo_min_key_list_version := 0,
                   repo_public_key := undefined},
                 stored("myrepo", State)).

add_root_keys_default_threshold_test(Config) ->
    {Path, Pem} = root_key("root.pem", secp384r1, Config),
    State = run(["add", "myrepo", "https://repo.example.com", "--root-key", Path]),
    ?assertMatch(#{repo_root_keys := [Pem], repo_root_threshold := 1}, stored("myrepo", State)).

add_root_keys_twice_test(Config) ->
    {Path, Pem} = root_key("root.pem", secp384r1, Config),
    State = run(["add", "myrepo", "https://repo.example.com", "--root-key", Path,
                 "--root-key", Path]),
    ?assertMatch(#{repo_root_keys := [Pem]}, stored("myrepo", State)),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_threshold, 2, 1}}},
                 run(["add", "other", "https://repo.example.com", "--root-key", Path,
                      "--root-key", Path, "--root-threshold", "2"])).

add_root_key_not_ecdsa_test(Config) ->
    Rsa = public_key:generate_key({rsa, 2048, 65537}),
    RsaPath = write_public_key("rsa.pem", Rsa, Config),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_key, RsaPath, not_a_root_key}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", RsaPath])),
    TextPath = filename:join(?config(dir, Config), "text.pem"),
    ok = file:write_file(TextPath, <<"not a key">>),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_key, TextPath, not_a_root_key}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", TextPath])).

add_root_key_missing_file_test(Config) ->
    Path = filename:join(?config(dir, Config), "missing.pem"),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_key, Path, enoent}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", Path])).

add_root_key_with_public_key_test(Config) ->
    {Path, _Pem} = root_key("root.pem", secp384r1, Config),
    ?assertError({error, {rebar3_hex_repo, {root_key_conflict, "root-key", "public-key"}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", Path,
                      "--public-key", Path])),
    ?assertError({error, {rebar3_hex_repo, {root_key_conflict, "root-key", "fetch-public-key"}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", Path,
                      "--fetch-public-key", "SHA256:abc"])).

add_root_keys_organization_test(Config) ->
    {Path, _Pem} = root_key("root.pem", secp384r1, Config),
    ?assertError({error, {rebar3_hex_repo, {root_key_organization, "root-key", <<"myrepo">>}}},
                 run(["add", "myrepo:org", "https://repo.example.com", "--root-key", Path])).

add_root_threshold_too_high_test(Config) ->
    {Path, _Pem} = root_key("root.pem", secp384r1, Config),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_threshold, 2, 1}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", Path,
                      "--root-threshold", "2"])),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_threshold, 0, 1}}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-key", Path,
                      "--root-threshold", "0"])).

add_root_threshold_without_root_keys_test(_Config) ->
    ?assertError({error, {rebar3_hex_repo, root_threshold_requires_root_keys}},
                 run(["add", "myrepo", "https://repo.example.com", "--root-threshold", "1"])).

set_root_threshold_test(Config) ->
    {Path1, _} = root_key("root1.pem", secp384r1, Config),
    {Path2, _} = root_key("root2.pem", secp384r1, Config),
    run(["add", "myrepo", "https://repo.example.com", "--root-key", Path1, "--root-key", Path2]),
    State = run(["set", "myrepo", "--root-threshold", "2"]),
    ?assertMatch(#{repo_root_keys := [_, _], repo_root_threshold := 2}, stored("myrepo", State)),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_threshold, 3, 2}}},
                 run(["set", "myrepo", "--root-threshold", "3"])).

set_root_keys_keeps_threshold_test(Config) ->
    {Path1, _} = root_key("root1.pem", secp384r1, Config),
    {Path2, _} = root_key("root2.pem", secp384r1, Config),
    {Path3, Pem3} = root_key("root3.pem", secp384r1, Config),
    {Path4, Pem4} = root_key("root4.pem", secp384r1, Config),
    run(["add", "myrepo", "https://repo.example.com", "--root-key", Path1, "--root-key", Path2,
         "--root-threshold", "2"]),
    State = run(["set", "myrepo", "--root-key", Path3, "--root-key", Path4]),
    ?assertMatch(#{repo_root_keys := [Pem3, Pem4], repo_root_threshold := 2},
                 stored("myrepo", State)),
    ?assertError({error, {rebar3_hex_repo, {invalid_root_threshold, 2, 1}}},
                 run(["set", "myrepo", "--root-key", Path3])).

%% rebar3 merges the stored config over the Hex.pm defaults, so the stored
%% config has to replace the threshold and the lowest key list version too.
set_root_keys_on_hexpm_test(Config) ->
    {Path, Pem} = root_key("root.pem", secp384r1, Config),
    State = run(["set", "hexpm", "--url", "https://mirror.example.com", "--root-key", Path]),
    ?assertMatch(#{repo_root_keys := [Pem],
                   repo_root_threshold := 1,
                   repo_min_key_list_version := 0,
                   repo_public_key := undefined},
                 stored("hexpm", State)).

set_public_key_disables_root_keys_test(Config) ->
    {RootPath, _} = root_key("root.pem", secp384r1, Config),
    Rsa = public_key:generate_key({rsa, 2048, 65537}),
    RsaPath = write_public_key("rsa.pem", Rsa, Config),
    {ok, RsaPem} = file:read_file(RsaPath),
    run(["add", "myrepo", "https://repo.example.com", "--root-key", RootPath]),
    State = run(["set", "myrepo", "--public-key", RsaPath]),
    ?assertMatch(#{repo_public_key := RsaPem, repo_root_keys := undefined},
                 stored("myrepo", State)).

show_root_keys_test(Config) ->
    {Path1, Pem1} = root_key("root1.pem", secp384r1, Config),
    {Path2, Pem2} = root_key("root2.pem", secp256r1, Config),
    State = run(["add", "myrepo", "https://repo.example.com", "--root-key", Path1,
                 "--root-key", Path2, "--root-threshold", "2"]),
    Summary = rebar3_hex_config:root_keys_summary(stored("myrepo", State)),
    ?assertEqual("2 of 2: " ++ hex_repo:fingerprint(Pem1) ++ ", " ++ hex_repo:fingerprint(Pem2),
                 Summary),
    ?assertEqual("", rebar3_hex_config:public_key_fingerprint(stored("myrepo", State))),
    run(["show", "myrepo"]),
    run(["show", "hexpm"]).

%%%%%%%%%%%%%%%%%%
%%% Changeling %%%
%%%%%%%%%%%%%%%%%%

changeling_valid_names_test(Config) -> changeling_case("valid-names", Config).

changeling_valid_package_test(Config) -> changeling_case("valid-package", Config).

changeling_two_of_three_roots_test(Config) ->
    changeling_case("intermediate-list-by-two-of-three-roots", Config).

changeling_one_root_signature_test(Config) ->
    changeling_case("intermediate-list-by-one-root", Config).

changeling_revoked_signing_key_test(Config) -> changeling_case("file-by-revoked-key", Config).

changeling_unlisted_signing_key_test(Config) -> changeling_case("file-by-unlisted-key", Config).

changeling_expired_signing_list_test(Config) -> changeling_case("signing-list-expired", Config).

changeling_expired_freshness_test(Config) -> changeling_case("freshness-expired", Config).

%% Adds the repository of a changeling case with `rebar3 hex repo add', then
%% fetches the registry file of the case with the stored config, the way
%% rebar3 does: key lists first, then the file.
changeling_case(Name, Config) ->
    Run = post(?config(changeling_url, Config) ++ "/runs?case=" ++ Name),
    #{<<"repository">> := Repo, <<"repository_url">> := Url, <<"case">> := Case} = Run,
    #{<<"root_keys">> := RootKeys, <<"root_threshold">> := Threshold, <<"min_version">> := 0,
      <<"steps">> := [#{<<"action">> := <<"fetch">>, <<"path">> := Path, <<"result">> := Result,
                        <<"error">> := Expected, <<"wait_seconds">> := 0}]} = Case,
    KeyArgs = lists:append(
        [["--root-key", write_pem("root" ++ integer_to_list(N) ++ ".pem", Pem, Config)]
         || {N, Pem} <- lists:zip(lists:seq(1, length(RootKeys)), RootKeys)]),
    RepoName = binary_to_list(Repo),
    State = run(["add", RepoName, binary_to_list(Url), "--root-threshold",
                 integer_to_list(Threshold) | KeyArgs]),
    Base = maps:without([repo_root_keys, repo_root_threshold, repo_min_key_list_version],
                        hex_core:default_config()),
    RepoConfig = maps:merge(Base, (stored(RepoName, State))#{repo_name => Repo}),
    Fetched =
        case hex_repo:update_key_lists(RepoConfig) of
            {ok, KeyLists, _Info} -> fetch(Path, RepoConfig#{repo_key_lists => KeyLists});
            {error, _} = Error -> Error
        end,
    case {Result, Fetched} of
        {<<"ok">>, {ok, {200, _Headers, _Body}}} -> ok;
        {<<"error">>, {error, Reason}} -> ?assertEqual(Expected, error_name(Reason));
        _ -> ct:fail({Name, Result, Fetched})
    end.

error_name(Reason) when is_atom(Reason) -> atom_to_binary(Reason, utf8);
error_name(Reason) when is_tuple(Reason) -> error_name(element(1, Reason)).

fetch(<<"names">>, RepoConfig) -> hex_repo:get_names(RepoConfig);
fetch(<<"versions">>, RepoConfig) -> hex_repo:get_versions(RepoConfig);
fetch(<<"packages/", Package/binary>>, RepoConfig) -> hex_repo:get_package(RepoConfig, Package).

post(Url) ->
    {ok, {{_, 201, _}, _Headers, Body}} =
        httpc:request(post, {Url, [], "application/json", <<>>}, [], [{body_format, binary}]),
    jsone:decode(Body).

%%%%%%%%%%%%%%%%%%
%%%  Helpers   %%%
%%%%%%%%%%%%%%%%%%

run(Args) ->
    {ok, State} = test_utils:mock_command(rebar3_hex_repo, Args, [], rebar_state:new()),
    {ok, State1} = rebar3_hex_repo:do(State),
    State1.

stored(Name, State) ->
    maps:get(list_to_binary(Name), rebar3_hex_config:auth_config(State)).

root_key(File, Curve, Config) ->
    Key = public_key:generate_key({namedCurve, Curve}),
    Path = write_public_key(File, Key, Config),
    {ok, Pem} = file:read_file(Path),
    {Path, Pem}.

write_public_key(File, PrivateKey, Config) ->
    Entry = public_key:pem_entry_encode('SubjectPublicKeyInfo', public_key(PrivateKey)),
    write_pem(File, public_key:pem_encode([Entry]), Config).

public_key(#'ECPrivateKey'{parameters = Params, publicKey = Point}) ->
    {#'ECPoint'{point = Point}, Params};
public_key(#'RSAPrivateKey'{modulus = Modulus, publicExponent = Exponent}) ->
    #'RSAPublicKey'{modulus = Modulus, publicExponent = Exponent}.

write_pem(File, Pem, Config) ->
    Path = filename:join(?config(dir, Config), File),
    ok = file:write_file(Path, Pem),
    Path.
