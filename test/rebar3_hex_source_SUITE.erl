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
        checkout,
        copied_readme,
        tagged_app,
        path_limits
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

checkout(Config) ->
    {State, Repo, App} = stub(Config, "demo"),
    Dir = rebar_app_info:dir(App),
    AppSrc = rebar_app_info:app_file_src(App),
    {ok, [{application, Name, Details}]} = file:consult(AppSrc),
    put_links(AppSrc, Name, Details, [{"GitHub", "https://github.com/acme/demo.git/"}]),
    write(
        Dir,
        "README.md",
        "[examples](./my%20examples/?q#part) <a href='src'>source</a>\n"
        "[bad](%2fother) [missing](nowhere) [file](src/demo.erl)"
    ),
    write(Dir, "my examples/example.erl", ""),
    write(Dir, "other/example.erl", ""),
    Sha = init_git(Dir),
    Meta = metadata(State, Repo, App),
    ?assertMatch(
        #{
            <<"source_url">> := ?URL,
            <<"source_ref">> := Sha,
            <<"source_paths">> := [
                [<<"README.md">>, <<"my examples">>, <<"my examples">>, <<"directory">>],
                [<<"README.md">>, <<"src">>, <<"src">>, <<"directory">>]
            ]
        },
        Meta
    ),
    ?assertEqual(Meta, metadata(State, Repo, App)),
    write(Dir, "src/demo.erl", "changed"),
    ?assertEqual(#{<<"source_url">> => ?URL}, source_fields(metadata(State, Repo, App))),
    put_links(AppSrc, Name, Details, [{"GitHub", ?URL}, {"Source", "https://github.com/other/demo"}]),
    ?assertEqual(#{}, source_fields(metadata(State, Repo, App))).

copied_readme(Config) ->
    {State, Repo, App} = stub(Config, "subdir"),
    Dir = rebar_app_info:dir(App),
    Root = filename:dirname(Dir),
    Text = "[test](subdir/src/subdir.erl) ![logo](assets/logo.png) [more](assets)",
    write(Root, "README.md", Text),
    write(Root, "assets/logo.png", "logo"),
    Sha = init_git(Root),
    write(Dir, "README.md", Text),
    App1 = rebar_app_info:set(App, hex, [{source_url, ?URL}]),
    ?assertMatch(
        #{
            <<"source_ref">> := Sha,
            <<"source_directory">> := <<"subdir">>,
            <<"source_paths">> := [
                [_, <<"assets">>, <<"assets">>, <<"directory">>],
                [_, <<"assets/logo.png">>, <<"assets/logo.png">>, <<"file">>],
                [_, <<"subdir/src/subdir.erl">>, <<"subdir/src/subdir.erl">>, <<"file">>]
            ]
        },
        metadata(State, Repo, App1)
    ),
    App2 = rebar_app_info:set(App, hex, [{source_url, ?URL}, {source_ref, "missing-tag"}]),
    ?assertEqual(
        #{
            <<"source_url">> => ?URL,
            <<"source_ref">> => <<"missing-tag">>,
            <<"source_directory">> => <<"subdir">>
        },
        source_fields(metadata(State, Repo, App2))
    ),
    git(Root, "remote set-url origin git@github.com:someone/else.git"),
    ?assertEqual(#{<<"source_url">> => ?URL}, source_fields(metadata(State, Repo, App1))).

tagged_app(Config) ->
    {State, Repo, App} = stub(Config, "child"),
    Dir = rebar_app_info:dir(App),
    Root = filename:dirname(Dir),
    write(Root, "examples/demo.erl", ""),
    write(Dir, "README.markdown", "[see][example]\n[example]: ../examples\n"),
    init_git(Root),
    git(Root, "tag v0.1.0"),
    Docs = [{source_url, ?URL}, {source_url_pattern, <<?URL/binary, "/blob/v0.1.0/child/%{path}">>}],
    App1 = rebar_app_info:set(App, ex_doc, Docs),
    ?assertMatch(
        #{
            <<"source_ref">> := <<"v0.1.0">>,
            <<"source_directory">> := <<"child">>,
            <<"source_paths">> := [
                [<<"README.markdown">>, <<"../examples">>, <<"examples">>, <<"directory">>]
            ]
        },
        metadata(State, Repo, App1)
    ),
    Different = rebar_app_info:set(App1, hex, [{source_url_pattern, "https://example.org/other/%{path}"}]),
    ?assertNot(maps:is_key(<<"source_paths">>, metadata(State, Repo, Different))).

path_limits(Config) ->
    Dir = ?config(priv_dir, Config),
    Doc = <<"README.md">>,
    Files = [Doc, <<"README.markdown">>],
    Tree = maps:from_list([{integer_to_binary(I), {<<"040000">>, <<>>}} || I <- lists:seq(1, 257)]),
    write(Dir, "README.markdown", "[test](1)"),
    write(Dir, Doc, "[test](2) [test](/2)"),
    ?assertMatch(
        [[Doc, <<"2">>, <<"2">>, <<"directory">>]],
        rebar3_hex_source_paths:entries(Dir, Files, undefined, Tree)
    ),
    write(Dir, Doc, [io_lib:format("[test](~p)", [I]) || I <- lists:seq(1, 257)]),
    ?assertEqual([], rebar3_hex_source_paths:entries(Dir, Files, undefined, Tree)),
    Long = [<<(binary:copy(<<"a">>, 180))/binary, (integer_to_binary(I))/binary>> || I <- lists:seq(1, 50)],
    LongTree = maps:from_list([{Path, {<<"040000">>, <<>>}} || Path <- Long]),
    write(Dir, Doc, [["[test](", Path, ")"] || Path <- Long]),
    ?assertEqual([], rebar3_hex_source_paths:entries(Dir, Files, undefined, LongTree)).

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

write(Dir, Name, Text) ->
    Path = filename:join(Dir, Name),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, Text).

init_git(Dir) ->
    git(Dir, "init -q"),
    git(Dir, "remote add origin git@github.com:acme/demo.git"),
    git(Dir, "add -f ."),
    git(Dir, "-c user.email=test@example.com -c user.name=test commit -qm initial"),
    list_to_binary(string:trim(git(Dir, "rev-parse HEAD"))).

git(Dir, Args) ->
    {ok, Output} = rebar_utils:sh("git " ++ Args, [{cd, Dir}, return_on_error]),
    Output.
