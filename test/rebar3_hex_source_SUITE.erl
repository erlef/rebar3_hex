-module(rebar3_hex_source_SUITE).

-compile(export_all).
-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(URL, <<"https://github.com/acme/demo">>).

all() ->
    [
        ex_doc,
        other_providers,
        explicit_pattern,
        build_destination,
        private_package,
        invalid_metadata,
        application_links
    ].

ex_doc(Config) ->
    {State, Repo, App} = stub(Config, "exdoc"),
    Docs = [{source_url, ?URL}, {source_directory, <<"apps/demo">>}],
    App1 = rebar_app_info:set(App, ex_doc, Docs),
    ?assertMatch(
        #{
            <<"source_url">> := ?URL,
            <<"source_ref">> := <<"v0.1.0">>,
            <<"source_directory">> := <<"apps/demo">>
        },
        metadata(State, Repo, App1)
    ),
    App2 = rebar_app_info:set(App1, ex_doc, [{prefix_ref_vsn_with_v, false} | Docs]),
    ?assertMatch(#{<<"source_ref">> := <<"0.1.0">>}, metadata(State, Repo, App2)),
    App3 = rebar_app_info:set(App2, hex, [{source_ref, "release/1"}]),
    ?assertMatch(
        #{<<"source_ref">> := <<"release/1">>, <<"source_url">> := ?URL}, metadata(State, Repo, App3)
    ),
    Other = rebar_app_info:set(App1, hex, [{source_url, "https://gitlab.com/group/other"}]),
    ?assertEqual(
        #{<<"source_url">> => <<"https://gitlab.com/group/other">>},
        source_fields(metadata(State, Repo, Other))
    ),
    Path = filename:join(rebar_app_info:dir(App), "docs.config"),
    ok = file:write_file(Path, io_lib:format("~p.~n{prefix_ref_vsn_with_v, false}.~n", [hd(Docs)])),
    ?assertMatch(
        #{<<"source_url">> := ?URL, <<"source_ref">> := <<"v0.1.0">>},
        metadata(State, Repo, rebar_app_info:set(App, ex_doc, Path))
    ).

other_providers(Config) ->
    {State, Repo, App} = stub(Config, "providers"),
    Hex = [
        {source_url, "https://gitlab.com/group/sub/demo"},
        {source_ref, "release/1"},
        {source_directory, "apps/demo"}
    ],
    lists:foreach(
        fun(Opts) ->
            Configured = rebar_app_info:set(App, hex, Hex ++ Opts),
            ?assertMatch(
                #{
                    <<"source_url">> := <<"https://gitlab.com/group/sub/demo">>,
                    <<"source_ref">> := <<"release/1">>,
                    <<"source_directory">> := <<"apps/demo">>
                },
                metadata(State, Repo, Configured)
            )
        end,
        [[], [{doc, edoc}], [{doc, custom}]]
    ).

explicit_pattern(Config) ->
    {State, Repo, App} = stub(Config, "pattern"),
    Pattern = <<"https://code.example.org/view/%{path}">>,
    Docs = [{source_url, ?URL}, {source_url_pattern, <<Pattern/binary, "#L%{line}">>}],
    App1 = rebar_app_info:set(App, ex_doc, Docs),
    ?assertMatch(#{<<"source_url_pattern">> := Pattern}, metadata(State, Repo, App1)),
    lists:foreach(
        fun(Override) ->
            WithOverride = rebar_app_info:set(App1, hex, [Override]),
            ?assertNot(maps:is_key(<<"source_url_pattern">>, metadata(State, Repo, WithOverride)))
        end,
        [{source_ref, "release/1"}, {source_directory, "apps/demo"}]
    ),
    Other = <<"https://example.org/src/%{path}">>,
    App2 = rebar_app_info:set(App1, hex, [{source_url_pattern, Other}, {source_ref, "release/1"}]),
    ?assertMatch(#{<<"source_url_pattern">> := Other}, metadata(State, Repo, App2)).

build_destination(Config) ->
    {State, Repo, App} = stub(Config, "destination"),
    WithUrl = rebar_app_info:set(App, hex, [{source_url, ?URL}]),
    State1 = rebar_state:project_apps(State, [WithUrl]),
    Build = fun(Args) ->
        {ok, Command} = test_utils:mock_command(
            rebar3_hex_build, ["package" | Args], [{repos, [Repo]}], State1
        ),
        {ok, _} = rebar3_hex_build:do(Command),
        Path = filename:join([rebar_app_info:out_dir(App), "hex", "destination-0.1.0.tar"]),
        {ok, Tar} = file:read_file(Path),
        {ok, #{metadata := Metadata}} = hex_tarball:unpack(Tar, memory),
        source_fields(Metadata)
    end,
    ?assertEqual(#{<<"source_url">> => ?URL}, Build([])),
    ?assertEqual(#{}, Build(["--repo", "hexpm:acme"])).

private_package(Config) ->
    {State, Repo, App} = stub(Config, "private"),
    App1 = rebar_app_info:set(App, hex, [{source_url, ?URL}, {source_ref, "main"}]),
    lists:foreach(
        fun(Private) ->
            ?assertEqual(#{}, source_fields(metadata(State, Private, App1)))
        end,
        [
            Repo#{name => <<"hexpm:acme">>},
            Repo#{repo_organization => <<"acme">>},
            Repo#{api_organization => <<"acme">>},
            Repo#{api_repository => <<"acme">>},
            Repo#{api_url => <<"https://example.org/api">>},
            Repo#{name => <<"other">>}
        ]
    ).

invalid_metadata(Config) ->
    {State, Repo, App} = stub(Config, "invalid"),
    lists:foreach(
        fun(Option) ->
            ?assertEqual(#{}, source_fields(metadata(State, Repo, rebar_app_info:set(App, hex, [Option]))))
        end,
        [
            {source_url, "https://user@example.com/demo"},
            {source_url, "https://example.org/demo?ref"},
            {source_url, "https://example.org/a%2Fb"},
            {source_url, "https://example.org/%2e%2e"},
            {source_url_pattern, "https://example.org/none"},
            {source_url_pattern, "https://github.com/acme/demo/blob/%{path}/file"},
            {source_url_pattern, "https://example.org/%{path}/%{path}"}
        ]
    ).

application_links(Config) ->
    {State, Repo, App} = stub(Config, "demo"),
    AppSrc = rebar_app_info:app_file_src(App),
    {ok, [{application, Name, Details}]} = file:consult(AppSrc),
    put_links(AppSrc, Name, Details, [{"GitHub", "https://github.com/acme/demo.git/"}]),
    ?assertEqual(#{<<"source_url">> => ?URL}, source_fields(metadata(State, Repo, App))),
    put_links(AppSrc, Name, Details, [{"GitHub", ?URL}, {"Source", "https://github.com/other/demo"}]),
    ?assertEqual(#{}, source_fields(metadata(State, Repo, App))).

stub(Config, Name) ->
    {State, _, App} = test_utils:make_stub(#{
        type => app, dir => filename:join(?config(priv_dir, Config), Name), name => Name
    }),
    {State, (hex_core:default_config())#{name => <<"hexpm">>}, App}.

metadata(State, Repo, App) ->
    {ok, #{tarball := Tar}} = rebar3_hex_build:create_package(State, Repo, App),
    {ok, #{metadata := Metadata}} = hex_tarball:unpack(Tar, memory),
    Metadata.

source_fields(Meta) ->
    maps:with(
        [
            <<"source_url">>,
            <<"source_ref">>,
            <<"source_directory">>,
            <<"source_url_pattern">>,
            <<"source_paths">>
        ],
        Meta
    ).

put_links(Path, Name, Details, Links) ->
    ec_file:write_term(Path, {application, Name, lists:keyreplace(links, 1, Details, {links, Links})}).
