%% @private
-module(rebar3_hex_source).

-include("rebar3_hex.hrl").

-export([add/3, decode/1, valid_path/1]).

add(#{name := ?DEFAULT_HEX_REPO} = Repo, App, Meta) ->
    Keys = [api_url, api_repository, api_organization, repo_organization],
    case maps:with(Keys, Repo) =:= maps:with(Keys, hex_core:default_config()) of
        true -> source(App, Meta);
        false -> Meta
    end;
add(_, _, Meta) ->
    Meta.

source(App, #{<<"version">> := Version, <<"files">> := Files} = Meta) ->
    Hex = rebar_app_info:get(App, hex, []),
    ExDoc = rebar_app_info:get(App, ex_doc, []),
    Docs = docs_options(ExDoc),
    HexUrl = option(source_url, Hex),
    DocsUrl = option(source_url, Docs),
    %% A different repository must not inherit another project's paths or tag.
    Inherit = HexUrl =:= undefined orelse HexUrl =:= DocsUrl,
    Opts =
        case Inherit of
            true -> Hex ++ Docs;
            false -> Hex
        end,
    Url =
        case option(source_url, Opts) of
            undefined -> from_links(maps:get(<<"links">>, Meta, #{}));
            Configured -> Configured
        end,
    %% An inherited pattern would override the revision or directory set under hex.
    PatternOpts =
        case proplists:is_defined(source_ref, Hex) orelse proplists:is_defined(source_directory, Hex) of
            true -> Hex;
            false -> Opts
        end,
    Pattern = pattern(option(source_url_pattern, PatternOpts)),
    Meta1 = put(<<"source_url_pattern">>, Pattern, Meta),
    case valid_url(Url) andalso valid_url(root(Url)) of
        true ->
            Root = root(Url),
            UsesDocs = Inherit andalso (DocsUrl =/= undefined orelse ex_doc_provider(Hex)),
            Ref =
                case option(source_ref, Hex) of
                    undefined when UsesDocs -> docs_ref(Version, ExDoc);
                    Explicit -> Explicit
                end,
            Directory = option(source_directory, Opts),
            source_fields(Meta1, Root, Ref, Directory, rebar_app_info:dir(App), Files);
        false ->
            Meta1
    end.

ex_doc_provider(Hex) ->
    case proplists:get_value(doc, Hex) of
        ex_doc -> true;
        #{provider := ex_doc} -> true;
        _ -> false
    end.

source_fields(Meta, Root, Ref, Directory, Dir, Files) ->
    Checkout =
        case route(Root) of
            undefined -> #{};
            _ -> rebar3_hex_git:checkout(Dir, Root, Ref, Files)
        end,
    SrcDir = fallback(Directory, maps:get(directory, Checkout, undefined)),
    Revision = fallback(Ref, maps:get(sha, Checkout, undefined)),
    WithRef = put(<<"source_ref">>, Revision, Meta#{<<"source_url">> => Root}),
    Fields = put(<<"source_directory">>, SrcDir, WithRef),
    %% A custom pattern may point at a different revision or directory.
    case Checkout of
        #{sha := _, directory := SrcDir, tree := Tree} ->
            Pattern = maps:get(<<"source_url_pattern">>, Meta, undefined),
            case Pattern =:= undefined orelse Pattern =:= file_pattern(Root, Revision, SrcDir) of
                true ->
                    put(
                        <<"source_paths">>, rebar3_hex_source_paths:entries(Dir, Files, SrcDir, Tree), Fields
                    );
                false ->
                    Fields
            end;
        _ ->
            Fields
    end.

fallback(undefined, Value) -> Value;
fallback(Value, _) -> Value.

put(_, undefined, Meta) -> Meta;
put(_, [], Meta) -> Meta;
put(Key, Value, Meta) -> Meta#{Key => Value}.

%% ExDoc also accepts an external configuration file. Read Erlang terms only.
docs_options([H | _] = Opts) when is_tuple(H); is_atom(H) -> Opts;
docs_options([H | _] = Path) when is_integer(H) ->
    case filename:extension(Path) of
        ".config" ->
            case file:consult(Path) of
                {ok, Terms} -> Terms;
                _ -> []
            end;
        _ ->
            []
    end;
docs_options(_) ->
    [].

%% rebar3_ex_doc passes --source-ref on the command line.
docs_ref(Version, Opts) when is_list(Opts) ->
    case proplists:get_value(prefix_ref_vsn_with_v, Opts, true) of
        false -> Version;
        _ -> <<"v", Version/binary>>
    end;
docs_ref(Version, _) ->
    <<"v", Version/binary>>.

option(Key, Opts) ->
    case proplists:get_value(Key, Opts) of
        Value when is_list(Value); is_binary(Value) ->
            case unicode:characters_to_binary(Value) of
                Bin when is_binary(Bin), Key =:= source_url -> string:trim(Bin, trailing, "/");
                Bin when is_binary(Bin), Key =:= source_url_pattern -> Bin;
                Bin ->
                    case valid_path(Bin) of
                        true -> Bin;
                        false -> undefined
                    end
            end;
        _ ->
            undefined
    end.

from_links(Links) ->
    Labels = [<<"github">>, <<"gitlab">>, <<"bitbucket">>, <<"repository">>, <<"source">>, <<"source code">>],
    Roots = lists:usort([
        root(Url)
     || {Label, Link} <- maps:to_list(Links),
        is_binary(Label),
        is_binary(Link),
        lists:member(string:lowercase(string:trim(Label)), Labels),
        Url <- [string:trim(Link, trailing, "/")],
        valid_url(Url),
        route(Url) =/= undefined,
        [_, _, _, _, _] <- [binary:split(Url, <<"/">>, [global])]
    ]),
    case Roots of
        [Only] -> Only;
        _ -> undefined
    end.

root(Url) ->
    case route(Url) of
        undefined -> Url;
        _ -> re:replace(Url, "\\.git$", "", [{return, binary}])
    end.

route(<<"https://github.com/", Repo/binary>>) -> route(Repo, "/blob/", false);
route(<<"https://gitlab.com/", Repo/binary>>) -> route(Repo, "/-/blob/", true);
route(<<"https://bitbucket.org/", Repo/binary>>) -> route(Repo, "/src/", false);
route(_) -> undefined.

route(Repo, Route, Subgroups) ->
    Pattern =
        case Subgroups of
            true -> "^(?:[\\w.-]+/)+[\\w.-]+$";
            false -> "^[\\w.-]+/[\\w.-]+$"
        end,
    case re:run(Repo, Pattern, [{capture, none}]) of
        match -> list_to_binary(Route);
        nomatch -> undefined
    end.

file_pattern(Root, Ref, Directory) ->
    Route = route(Root),
    Prefix =
        case Directory of
            undefined -> <<>>;
            _ -> <<(uri_string:quote(Directory, "/"))/binary, "/">>
        end,
    <<Root/binary, Route/binary, (uri_string:quote(Ref, "/"))/binary, "/", Prefix/binary, "%{path}">>.

pattern(undefined) ->
    undefined;
pattern(Value) ->
    Pattern = re:replace(Value, "#(?:L|cl-)%\\{line\\}$", "", [{return, binary}]),
    case binary:split(Pattern, <<"%{path}">>, [global]) of
        [Before, After] when byte_size(Pattern) =< 2048 ->
            case
                valid_url(<<Before/binary, "file", After/binary>>) andalso
                    re:run(Before, "^https://[^/]+/", [{capture, none}]) =:= match andalso
                    valid_placeholder(Before)
            of
                true -> Pattern;
                false -> undefined
            end;
        _ ->
            undefined
    end.

%% On supported hosts the placeholder belongs after the revision.
valid_placeholder(Before) ->
    case re:run(Before, "^(.+)(/blob/|/-/blob/|/src/)[^/]*$", [{capture, all_but_first, binary}, ungreedy]) of
        {match, [Root, Route]} -> route(Root) =/= Route;
        nomatch -> true
    end.

valid_url(<<"https://", _/binary>> = Url) when byte_size(Url) =< 2048 ->
    case uri_string:parse(Url) of
        #{host := Host, path := <<"/", Path/binary>>} = Uri when Host =/= <<>> ->
            maps:with([userinfo, query, fragment], Uri) =:= #{} andalso valid_path(decode(Path));
        _ ->
            false
    end;
valid_url(_) ->
    false.

decode(Path) when byte_size(Path) =< 2048 ->
    case re:run(Path, "%(?:2f|5c)|%(?![0-9a-f]{2})", [caseless, {capture, none}]) of
        nomatch ->
            case uri_string:percent_decode(Path) of
                Bin when is_binary(Bin) -> Bin;
                _ -> undefined
            end;
        match ->
            undefined
    end;
decode(_) ->
    undefined.

valid_path(Path) when is_binary(Path), byte_size(Path) =< 4096 ->
    unicode:characters_to_binary(Path) =:= Path andalso
        re:run(Path, "[\\x00-\\x1f\\x7f\\\\]", [{capture, none}]) =:= nomatch andalso
        lists:all(
            fun(Part) -> Part =/= <<>> andalso Part =/= <<".">> andalso Part =/= <<"..">> end,
            binary:split(Path, <<"/">>, [global])
        );
valid_path(_) ->
    false.
