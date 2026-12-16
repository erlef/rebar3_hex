%% @private
-module(rebar3_hex_source_paths).

-export([entries/4]).

entries(Dir, Files, Directory, Tree) ->
    Prefix =
        case Directory of
            undefined -> <<>>;
            _ -> <<Directory/binary, "/">>
        end,
    Rows = lists:usort(lists:append([entries_for(Dir, Doc, Prefix, Tree) || Doc <- documents(Files)])),
    %% Compact JSON array delimiters, string quotes, commas and escaped quotes.
    Size =
        1 + 14 * length(Rows) +
            lists:sum([byte_size(V) + length(binary:matches(V, <<$">>)) || Row <- Rows, V <- Row]),
    case length(Rows) =< 256 andalso Size =< 16384 of
        true -> Rows;
        false -> []
    end.

%% Match the package page's choice of one Markdown document per tab.
documents(Files) ->
    Names =
        <<"^(readme|changelog|license|security|threat[-_]?model|support|acknowledge?ments)\\.(md|markdown)\\z">>,
    Matches = [
        {kind(Name), Ext =/= <<"md">>, File}
     || File <- Files,
        {match, [Name, Ext]} <- [re:run(string:lowercase(File), Names, [{capture, all_but_first, binary}])]
    ],
    [File || {_, _, File} <- lists:ukeysort(1, lists:sort(Matches))].

kind(<<"acknowledgements">>) -> <<"acknowledgments">>;
kind(<<"threat", _/binary>>) -> <<"threatmodel">>;
kind(Name) -> Name.

entries_for(Dir, Doc, Prefix, Tree) ->
    Base =
        case maps:is_key(<<Prefix/binary, Doc/binary>>, Tree) of
            true -> Prefix;
            false -> <<>>
        end,
    case file:read_file(filename:join(Dir, Doc)) of
        {ok, Text} ->
            [
                [Doc, Target, Path, Type]
             || Target <- targets(Text),
                Path <- [destination(Base, Target, Tree)],
                rebar3_hex_source:valid_path(Path),
                {Mode, _} <- [maps:get(Path, Tree, undefined)],
                Type <- [type(Mode)],
                Type =/= undefined,
                Type =:= <<"directory">> orelse Path =/= normalize(<<Prefix/binary, Target/binary>>)
            ];
        _ ->
            []
    end.

type(<<"040000">>) -> <<"directory">>;
type(<<"100644">>) -> <<"file">>;
type(<<"100755">>) -> <<"file">>;
type(_) -> undefined.

%% A README can already include the application directory in its links.
destination(<<>>, Target, _) ->
    Target;
destination(Base, Target, Tree) ->
    Path = normalize(<<Base/binary, Target/binary>>),
    case binary:match(Target, Base) of
        {0, _} when not is_map_key(Path, Tree) -> Target;
        _ -> Path
    end.

%% Only candidates matching both a Git entry and a rendered URL can be used.
targets(Text) ->
    Markers = <<"\\](?:\\(|:)|(?:href|src)=[\"']">>,
    Pattern = <<"(?:", Markers/binary, ")\\s*<?(?!//)([^\\s>\"')?#]+)">>,
    case re:run(Text, Pattern, [global, {capture, [1], binary}]) of
        nomatch ->
            [];
        {match, Matches} ->
            lists:usort([
                Target
             || [Path] <- Matches,
                re:run(Path, "^[a-zA-Z][a-zA-Z0-9+.-]*:", [{capture, none}]) =:= nomatch,
                Decoded <- [rebar3_hex_source:decode(Path)],
                is_binary(Decoded),
                Target <- [normalize(Decoded)],
                Target =/= <<>>
            ])
    end.

normalize(Path) ->
    Parts = lists:foldl(
        fun
            (<<>>, Acc) -> Acc;
            (<<".">>, Acc) -> Acc;
            (<<"..">>, [Part | Rest]) when Part =/= <<"..">> -> Rest;
            (Part, Acc) -> [Part | Acc]
        end,
        [],
        binary:split(Path, <<"/">>, [global])
    ),
    iolist_to_binary(lists:join("/", lists:reverse(Parts))).
