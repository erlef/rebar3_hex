%% @private
-module(rebar3_hex_git).

-include_lib("kernel/include/file.hrl").

-export([checkout/4]).

checkout(Dir, Root, Ref, Files) ->
    case os:find_executable("git") of
        false ->
            #{};
        Git ->
            Run = fun(Args) -> run(Git, Dir, Args) end,
            Origin = Run(["config", "--local", "--get", "remote.origin.url"]),
            case matches_origin(Origin, Root) of
                true -> inspect_tree(Run, Dir, Ref, Files);
                false -> #{}
            end
    end.

matches_origin(undefined, _) ->
    false;
matches_origin(Origin, <<"https://", Root/binary>>) ->
    Url = re:replace(Origin, "^git@([^:]+):", "ssh://git@\\1/", [{return, binary}]),
    case uri_string:parse(Url) of
        #{scheme := Scheme, host := Host, path := Path} = Uri ->
            Port = maps:get(port, Uri, undefined),
            Name = re:replace(Path, "(?:\\.git)?/?$", "", [{return, binary}]),
            Repo = <<Host/binary, Name/binary>>,
            ((Scheme =:= <<"https">> andalso (Port =:= undefined orelse Port =:= 443)) orelse
                (Scheme =:= <<"ssh">> andalso (Port =:= undefined orelse Port =:= 22))) andalso
                case Root of
                    <<"github.com/", _/binary>> -> string:lowercase(Repo) =:= string:lowercase(Root);
                    _ -> Repo =:= Root
                end;
        _ ->
            false
    end.

inspect_tree(Run, Dir, Ref, Files) ->
    case Run(["rev-parse", "--show-prefix", "--verify", "HEAD"]) of
        undefined ->
            #{};
        Info ->
            case binary:split(Info, <<"\n">>) of
                [Prefix, Sha] when byte_size(Sha) =:= 40 ->
                    Tree = tree(Run(["ls-tree", "-rtz", "--full-tree", Sha])),
                    Directory = string:trim(Prefix, trailing, "/"),
                    Base = directory(Directory, Tree),
                    case
                        Base =/= #{} andalso current(Run, Ref, Sha) andalso
                            lists:all(fun(File) -> matches(Dir, File, Prefix, Tree) end, Files)
                    of
                        true -> Base#{sha => Sha, tree => Tree};
                        false -> Base
                    end;
                _ ->
                    #{}
            end
    end.

directory(<<>>, _) ->
    #{directory => undefined};
directory(Dir, Tree) ->
    case maps:get(Dir, Tree, undefined) of
        {<<"040000">>, _} ->
            case rebar3_hex_source:valid_path(Dir) of
                true -> #{directory => Dir};
                false -> #{}
            end;
        _ ->
            #{}
    end.

current(_, undefined, _) -> true;
current(_, Sha, Sha) -> true;
current(_, <<"-", _/binary>>, _) -> false;
current(Run, Ref, Sha) -> Run(["rev-parse", "--verify", <<Ref/binary, "^{commit}">>]) =:= Sha.

tree(undefined) ->
    #{};
tree(Data) ->
    maps:from_list([
        {Path, {Mode, Hash}}
     || Row <- binary:split(Data, <<0>>, [global, trim]),
        [Info, Path] <- [binary:split(Row, <<"\t">>)],
        [Mode, _, Hash] <- [binary:split(Info, <<" ">>, [global])]
    ]).

%% Compare the inputs on disk, including the .app.src before version substitution.
%% A top-level Markdown file may be copied from the repository root.
matches(Dir, File, Prefix, Tree) ->
    Entry =
        case maps:find(<<Prefix/binary, File/binary>>, Tree) of
            {ok, Value} ->
                Value;
            error ->
                case re:run(File, "^[^/]+\\.(?:md|markdown)$", [caseless, {capture, none}]) of
                    match -> maps:get(File, Tree, undefined);
                    nomatch -> undefined
                end
        end,
    Path = filename:join(Dir, File),
    case {file:read_link_info(Path), Entry} of
        {{ok, #file_info{type = directory}}, _} ->
            true;
        {{ok, #file_info{type = regular}}, {Mode, Hash}} when Mode =:= <<"100644">>; Mode =:= <<"100755">> ->
            case file:read_file(Path) of
                {ok, Bytes} ->
                    Digest = crypto:hash(sha, ["blob ", integer_to_binary(byte_size(Bytes)), 0, Bytes]),
                    string:lowercase(binary:encode_hex(Digest)) =:= Hash;
                _ ->
                    false
            end;
        _ ->
            false
    end.

%% Use arguments directly and prevent lazy fetches in partial checkouts.
run(Git, Dir, Args) ->
    Env = [{"GIT_NO_LAZY_FETCH", "1"}, {"GIT_ALLOW_PROTOCOL", ""}],
    try
        open_port({spawn_executable, Git}, [
            binary,
            exit_status,
            stderr_to_stdout,
            {cd, Dir},
            {env, Env},
            {args, Args}
        ])
    of
        Port -> output(Port, [])
    catch
        error:_ -> undefined
    end.

output(Port, Acc) ->
    receive
        {Port, {data, Data}} ->
            output(Port, [Data | Acc]);
        {Port, {exit_status, 0}} ->
            re:replace(iolist_to_binary(lists:reverse(Acc)), "[\\r\\n]+$", "", [{return, binary}]);
        {Port, {exit_status, _}} ->
            undefined
    end.
