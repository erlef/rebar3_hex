% @doc `rebar3 hex publish' - publish packages and docs
%
%% Builds and publishing a new version of a package and docs.
%%
%% ```
%% $ rebar3 hex publish
%% '''
%%
%% The current authenticated user will be the package owner. Only package owners can publish the package,
%% new owners can be added with the `rebar3 hex owner' task.
%% 
%% Packages and documentation sizes are limited to 8mb compressed, and 64mb uncompressed.
%% By default this provider will build both a package tarball and docs tarball. Before attempting to
%% publish your package see the section below on documentation. 
%%  
%% For relative links and images on public Hex.pm package pages, see
%% <a href="rebar3_hex_build.html">the source link settings for rebar3 hex build</a>.
%% The same settings apply to package-only publishes.
%%
%% <h2> Publishing Documentation </h2>
%% 
%% By default rebar3_hex will not generate or publish docs. You must add a doc provider to your the hex config in either
%% your global `rebar.config' (i.e., `~/.config/rebar3/rebar.config') or locally in a projects `rebar.config'.
%%
%% We recommend using <a href="https://hexdocs.pm/rebar3_ex_doc/">rebar3_ex_doc</a> for publishing documentation along 
%% with your package for a  consistent format and style on hexpm. 
%% 
%% Example :
%% 
%% ```
%% {ex_doc, [
%%    {source_url, <<"https://github.com/namespace/your_app">>},
%%    {extras, [<<"README.md">>, <<"LICENSE">>]},
%%    {main, <<"readme">>}
%% ]}.
%%
%% {hex, [{doc, ex_doc}]}.
%% '''
%% 
%% Alternatively you can use the edoc provider that ships with rebar3 : 
%% 
%% ```erlang
%% {hex, [{doc, edoc}]}.
%% '''
%% 
%% The expected result of the task is the generated documentation located in the either `doc/' directory with an
%% `index.html' file or the directory you have configured the documentation provider to use.
%%
%% The documentation will be accessible at `https://hexdocs.pm/my_package/1.0.0', `https://hexdocs.pm/my_package' will always redirect to the latest published version.
%%
%% When a doc provider is configured documentation will be built and published automatically. To publish a package
%% without documentation run `mix rebar3 hex publish package' or to only publish documentation 
%% run `rebar3 hex publish docs'.
%%
%% <h2> Workload Identity </h2>
%%
%% Workload Identity, sometimes also known as "Trusted Publishing", lets a GitHub Actions job publish without
%% storing an API key. When the job has the `id-token: write' permission and no `HEX_API_KEY' or other Hex
%% credential is configured, `rebar3 hex publish' exchanges the job's OIDC token for a short-lived token that
%% can only publish this package. Configure a workload identity on hex.pm first. A public package is published
%% by its own workload identities and by the `write' workload identities with public packages of the
%% organizations that own it. Neither can create a public package, so its first release has to be published
%% with a regular account. A package in an organization's repository uses the organization's workload
%% identities, and one with the `write' role can also create the package.
%%
%% <h2> Staged publishing </h2>
%%
%% When publishing requires approval, the package and docs are staged. The task prints the approval URL and
%% expiry. Use `--wait' to wait for approval after staging the package and docs. Rejection or expiry makes the
%% command fail. Workload Identity tokens are renewed if they expire while waiting.
%%
%% <h2> Reverting a package </h2>
%%
%% A new package can be reverted or updated within 24 hours of it's initial publish, a new version of an existing 
%% package can be reverted or updated within one hour. Documentation have no limitations on when it can be updated.
%%
%% To update the package simply run the `rebar hex publish' task again. 
%% To revert run `rebar3 hex publish --revert VERSION' or to only revert the documentation 
%% run `rebar3 hex publish docs --revert VERSION'.
%%
%% If the last version is reverted, the package is removed.
%%
%% <h2> Command line options </h2>
%%
%% <ul>
%%  <li> `-a', `--app' - Specify which app you want to publish without being prompted to choose. This 
%%      option is required when reverting a package, otherwise it's only useful in the context of an umbrella.</li>
%%  <li> `-r', `--repo' - Specify the repository work with. This option is required when 
%%      you have multiple repositories configured, including organizations. The argument must 
%%      be a fully qualified repository name (e.g, `hexpm', `hexpm:my_org', `my_own_hexpm'). 
%%      Defaults to `hexpm'. 
%%   </li>
%%   <li> `-y', `--yes' - Publishes the package without any confirmation prompts </li>
%%   <li> `--wait' - Opens the approval URL and waits for the staged release to be approved </li>
%%   <li> `--replace' - Allows overwriting an existing package version if it exists. Private packages can always be 
%%          overwritten, public packages can only be overwritten within one hour after they were initially
%%          published.</li>
%%  <li>`--revert VERSION' - Revert the given version. If the last version is reverted, the package is removed.</li>
%%  <li> `--dry-run' - Performs a dry run of the publish task (i.e., it won't actually publish).</li>
%%  <li> `--doc-dir' - The option may be used in case there is no doc provider available for your desired method of
%%        generating documentation. Instead of finding and running a doc provider, rebar3_hex will simply gather 
%%        the files specified in the directory given to this option. Be sure your docs are up to date before publishing
%%        with this option.
%%  </li>
%% </ul>


-module(rebar3_hex_publish).

-export([ init/1
        , do/1
        , format_error/1
        ]).

-export([
         publish/4,
         publish_package/4
        , publish_docs/4
        ]).

-include("rebar3_hex.hrl").

-define(PROVIDER, publish).
-define(DEPS, [{default, lock}]).
-define(STAGED_POLL_INTERVAL, 5000).

%% ===================================================================
%% Public API
%% ===================================================================
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([{name, ?PROVIDER},
                                 {module, ?MODULE},
                                 {namespace, hex},
                                 {bare, true},
                                 {deps, ?DEPS},
                                 {example, "rebar3 hex publish"},
                                 {short_desc, "Publish a new version of your package and update the package"},
                                 {desc, support()},
                                 {opts, [rebar3_hex:repo_opt(),
                                         {yes, $y, "yes", {boolean, false}, help(yes)},
                                         {app, $a, "app", {string, undefined}, help(app)},
                                         {doc_dir, undefined, "doc-dir", {string, undefined}, help(yes)},
                                         {dry_run, undefined, "dry-run", {boolean, false}, help(dry_run)},
                                         {replace, undefined, "replace", {boolean, false}, help(replace)},
                                         {wait, undefined, "wait", {boolean, false}, help(wait)},
                                         {revert, undefined, "revert", string, help(revert)}]}]),
    State1 = rebar_state:add_provider(State, Provider),
    {ok, State1}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, term()}.
do(State) ->
    case rebar3_hex:task_state(State) of
        {ok, Task} ->
            handle_task(Task);
        {error, Reason} ->
            ?RAISE(Reason)
    end.

%% TODO: Move me somewhere else
-spec format_error(any()) -> iolist().
format_error(ErrList) when is_list(ErrList) ->
  F = fun(Err, Acc) ->
          ErrStr = format_error(Err),
          Acc ++ "     " ++ ErrStr ++ "\n"
      end,
  More = "\n     Please see https://hex.pm/docs/rebar3_publish for more info.\n",
  lists:foldl(F, "Validator Errors:\n", ErrList) ++ More;

format_error(no_apps_found) ->
    "publish can not continue, no apps were found.";

%% Option errors
format_error({app_not_found, AppName}) ->
     io_lib:format("App ~s specified with --app switch not found in project", [AppName]);
format_error({publish_package, app_switch_required}) ->
    "--app required when publishing with the package argument in a umbrella";
format_error({publish_docs, app_switch_required}) ->
    "--app required when publishing with the docs argument in a umbrella";
format_error({revert, app_switch_required}) ->
    "--app required when reverting in a umbrella with multiple apps";
format_error({required, repo}) ->
    "publish requires a repo name argument to identify the repo to publish to";
format_error({not_valid_repo, RepoName}) ->
    io_lib:format("No configuration for repository ~ts found.", [RepoName]);


%% Validation errors
format_error({validation_errors, Errs}) ->
    lists:map(fun(E) -> format_error(E) end, Errs);
format_error({has_contributors, AppName}) ->
    Err = "~ts.app.src : deprecated field contributors found",
    io_lib:format(Err, [AppName]);
format_error({has_maintainers, AppName}) ->
    Err = "~ts.app.src : deprecated field maintainers found",
    io_lib:format(Err, [AppName]);
format_error({no_description, AppName}) ->
    Err = "~ts.app.src : missing or empty description property",
    io_lib:format(Err, [AppName]);
format_error({no_license, AppName}) ->
    Err = "~ts.app.src : missing or empty licenses property",
    io_lib:format(Err, [AppName]);
format_error({invalid_licenses, Invalids, AppName}) ->
    InvalidLicenses = string:join([ "'" ++ L ++ "'" || L <- Invalids], ", "),
    Url = "See https://spdx.org/licenses/ for a list of valid license identifiers",
    Err = "~ts.app.src : invalid license types detected - ~ts~n~5c~ts~n",
    io_lib:format(Err, [AppName, InvalidLicenses, 32, Url]);
format_error({invalid_semver, {AppName, Version}}) ->
    Err = "~ts.app.src : non-semantic version number \"~ts\" found",
    io_lib:format(Err, [AppName, Version]);
format_error({invalid_semver_arg, Vsn}) ->
    io_lib:format("The version argument provided \"~s\" is not a valid semantic version.", [Vsn]);
format_error({has_unstable_deps, Deps}) ->
    MainMsg = "The following pre-release dependencies were found : ",
    DepList = [io_lib:format("~s - ~s ", [Pkg, Ver]) || {Pkg, Ver} <- Deps],
    Msg = [
        "In the future packages with pre-release dependencies will be considered unstable ",
        "and will be prevented from being published. ",
        "We recommend you upgrade your these dependencies as soon as possible"
    ],
    io_lib:format("~s~n~n~s~n~n~s~n", [MainMsg, DepList, Msg]);

format_error({non_hex_deps, Excluded}) ->
    Err = "Can not publish package because the following deps are not available"
         ++ " in hex: ~s",
    io_lib:format(Err, [string:join(Excluded, ", ")]);

%% create package errors
format_error({create_package, {error, Err}}) when is_list(Err) ->
    io_lib:format("Error creating package : ~ts", [Err]);

format_error({create_package,{error,{non_hex_deps, _}} = Error}) -> 
    rebar3_hex_build:format_error({build_package, Error});

%% create docs errors
format_error({create_docs, {error, {doc_provider_not_found, PrvName}}}) ->
   io_lib:format("The ~ts documentation provider could not be found", [PrvName]);
format_error({create_docs, {error, {doc_provider_failed, PrvName}}}) ->
   io_lib:format("The ~ts documentation provider failed", [PrvName]);
format_error({create_docs, {error, missing_doc_index}}) ->
    "No index.html file was found in expected docs directory.\n"
    "If you provided --doc-dir option ensure that your docs were generated before running this task.\n"
    "Otherwise, check that your preferred doc provider is properly generating docs outside the scope of this task.\n"
    "Once resolved, run rebar3 hex publish docs <options> to publish only the docs for this version of your package.\n";

%% publish package errors
format_error({publish_package, Name, Version, {error, #{<<"errors">> := Errors, <<"message">> := Message}}}) ->
    ErrorString = errors_to_string(Errors),
    io_lib:format("Failed to publish package ~ts - ~ts : ~ts~n\t~ts", [Name, Version, Message, ErrorString]);
format_error({publish_package, Name, Version, {error, #{<<"message">> := Message}}}) ->
    io_lib:format("Failed to publish package ~ts - ~ts : ~ts", [Name, Version, Message]);

%% publish docs errors
format_error({publish_docs, Name, Version, {error, #{<<"errors">> := Errors, <<"message">> := Message}}}) ->
    ErrorString = errors_to_string(Errors),
    io_lib:format("Failed to publish docs for ~ts - ~ts : ~ts~n\t~ts", [Name, Version, Message, ErrorString]);
format_error({publish_docs, Name, Version, {error, #{<<"message">> := Message}}}) ->
    Reason = case Message of
        <<"Page not found">> ->
            io_lib:format("the ~ts package at version ~ts could not be found.", [Name, Version]);
        Other ->
            Other
    end,
    io_lib:format("Failed to publish docs for ~ts - ~ts : ~ts", [Name, Version, Reason]);

%% revert package errors
format_error({revert_package, Name, Version, {error, #{<<"errors">> := Errors, <<"message">> := Message}}}) ->
    ErrorString = errors_to_string(Errors),
    io_lib:format("Failed to revert package ~ts - ~ts : ~ts~n\t~ts", [Name, Version, Message, ErrorString]);
format_error({revert_package, Name, Version, {error, #{<<"message">> := Message}}}) ->
    io_lib:format("Failed to revert package ~ts - ~ts : ~ts", [Name, Version, Message]);

%% revert docs errors
format_error({revert_docs, Name, Version, {error, #{<<"errors">> := Errors, <<"message">> := Message}}}) ->
    ErrorString = errors_to_string(Errors),
    io_lib:format("Failed to revert docs for ~ts - ~ts : ~ts~n\t~ts", [Name, Version, Message, ErrorString]);
format_error({revert_docs, Name, Version, {error, #{<<"message">> := Message}}}) ->
    io_lib:format("Failed to revert docs for ~ts - ~ts : ~ts", [Name, Version, Message]);

%% staged publishing errors
format_error(staged_release_changed_before_docs) ->
    "Staged release changed before its docs were staged";
format_error(staged_release_changed) ->
    "Staged release changed while waiting for approval";
format_error({staged_release, Status}) when Status =:= <<"rejected">>; Status =:= <<"expired">> ->
    io_lib:format("Staged release ~ts", [Status]);
format_error({staged_release, _Status}) ->
    "Unexpected staged release status";
format_error({staged_release_status, {error, {staged_url_outside_api, Url}}}) ->
    io_lib:format("Failed to read staged release status: ~ts is outside the configured API URL",
                  [printable(Url)]);
format_error({staged_release_status, Reason}) ->
    io_lib:format("Failed to read staged release status: ~tp", [Reason]);

%% Workload Identity errors
format_error({workload_identity, Scope, Reason}) ->
    "Workload Identity authentication failed, " ++ describe_workload_identity_error(Reason, Scope);

%% TODO: Check if this is dead code
%% Server errors
format_error(undefined_server_error) ->
    "Unknown server error";
format_error({status, Status}) ->
    rebar3_hex_client:pretty_print_status(Status);
format_error({status, Status, undefined_server_error}) ->
    "Unknown server error: " ++ rebar3_hex_client:pretty_print_status(Status);
format_error({status, Status, Error}) ->
  Message = maps:get(<<"message">>, Error, ""),
  Errors = maps:get(<<"errors">>, Error, ""),
  ErrorString = errors_to_string(Errors),
  Data =  [rebar3_hex_client:pretty_print_status(Status), Message, ErrorString],
  io_lib:format("Status Code: ~s~nHex Error: ~s~n\t~s", Data);

format_error(bad_command) ->
    "Invalid arguments, expected one of:\n\n"
    "rebar3 hex publish\n"
    "rebar3 hex publish package\n"
    "rebar3 hex publish docs\n";

format_error(Reason) ->
    rebar3_hex_error:format_error(Reason).

%% ===================================================================
%% Private
%% ===================================================================

%% ===================================================================
%% Publish package only operations
%% ===================================================================
handle_task(#{apps := []}) ->
    ?RAISE(no_apps_found);

handle_task(#{args := #{task := package, app := undefined}, multi_app := true}) ->
    ?RAISE({publish_package, app_switch_required});

handle_task(#{args := #{task := package, revert := Vsn, yes := Yes}, apps := [App]} = Task) ->
    #{repo := Repo, state := State} = Task,
    AppName = rebar_app_info:name(App),
    revert_package(State, Repo, AppName, Vsn, Yes);

handle_task(#{args := #{task := package}, apps := [App]} = Task) ->
    maybe_warn_about_single_app_args(Task),
    #{args := Args, repo := Repo, state := State} = Task,
    rebar_api:info("package argument given, will not publish docs", []),
    publish_package(State, Repo, App, Args);

handle_task(#{args := #{task := package, app := AppName}, apps := Apps} = Task) ->
    #{args := Args, repo := Repo, state := State} = Task,
    case rebar3_hex_app:find(Apps, AppName) of
        {error, app_not_found} ->
            ?RAISE({app_not_found, AppName});
        {ok, App} ->
            rebar_api:info("package argument given, will not publish docs", []),
            publish_package(State, Repo, App, Args)
    end,
    {ok, State};

%% ===================================================================
%% Publish docs only operations
%% ===================================================================
handle_task(#{args := #{task := docs, app := undefined}, multi_app := true}) ->
    ?RAISE({publish_docs, app_switch_required});

handle_task(#{args := #{task := docs, revert := Vsn}, apps := [App]} = Task) ->
    #{repo := Repo, state := State} = Task,
    AppName = rebar_app_info:name(App),
    revert_docs(State, Repo, AppName, Vsn);

handle_task(#{args := #{task := docs}, apps := [App]} = Task) ->
    #{args := Args, repo := Repo, state := State} = Task,
    rebar_api:info("docs argument given, will not publish package", []),
    publish_docs(State, Repo, App, Args),
    {ok, State};

handle_task(#{args := #{task := docs, app := AppName}, apps := Apps} = Task) ->
    case rebar3_hex_app:find(Apps, AppName) of
        {error, app_not_found} ->
            ?RAISE({app_not_found, AppName});
        {ok, App} ->
            #{args := Args, repo := Repo, state := State} = Task,
            rebar_api:info("docs argument given, will not publish package", []),
            publish_docs(State, Repo, App, Args),
            {ok, State}
    end;

%% ===================================================================
%% Revert operations
%% ===================================================================
handle_task(#{args := #{revert := _, app := undefined}, multi_app := true}) ->
    ?RAISE({revert, app_switch_required});

handle_task(#{args := #{revert := Vsn, yes := Yes}, apps := [App]} = Task) ->
    #{repo := Repo, state := State} = Task,
    AppName = rebar_app_info:name(App),
    revert_package(State, Repo, AppName, Vsn, Yes);

handle_task(#{args := #{revert := Vsn, app := AppName, yes := Yes}, apps := Apps} = Task) ->
    #{repo := Repo, state := State} = Task,
    case rebar3_hex_app:find(Apps, AppName) of
        {error, app_not_found} ->
            ?RAISE({app_not_found, AppName});
        {ok, _App} ->
            revert_package(State, Repo, AppName, Vsn, Yes)
    end;

%% ===================================================================
%% Publish package and docs (the default path)
%% ===================================================================

handle_task(#{args := #{task := undefined, app := undefined}, repo := Repo, state := State, apps := Apps} = Task) ->
    #{args := Args} = Task,
    maybe_warn_about_single_app_args(Task),
    Selected = rebar3_hex_io:select_apps(Apps),
    lists:foreach(fun(App) -> publish(State, Repo, App, Args) end, Selected),
    {ok, State};

handle_task(#{args := #{task := undefined, app := AppName},  apps := Apps, multi_app := true} = Task) ->
    case rebar3_hex_app:find(Apps, AppName) of
        {error, app_not_found} ->
            ?RAISE({app_not_found, AppName});
        {ok, App} ->
            #{args := Args, repo := Repo, state := State} = Task,
            publish(State, Repo, App, Args)
    end;

handle_task(_) -> 
    ?RAISE(bad_command).

publish(State, Repo, App, Args) ->
    maybe_warn_about_doc_config(State, Repo),
    case do_publish_package(State, Repo, App, Args) of
        abort ->
            {ok, State};
        {PackageResult, Auth} ->
            {DocsResult, _} = do_publish_docs(State, Repo, Auth, App, Args),
            finish_combined_publish(PackageResult, DocsResult, Repo, Auth, Args),
            {ok, State}
    end.


%%% ===================================================================
%%% package publishing and related functions
%%% ===================================================================

publish_package(State, Repo, App, Args) ->
    case do_publish_package(State, Repo, App, Args) of
        abort ->
            abort;
        {Result, Auth} ->
            finish_publish(Result, Repo, Auth, Args),
            {ok, State}
    end.

%% Returns the publish result and the repo config that authenticated it, so
%% the docs publish and the approval wait reuse the same credentials.
do_publish_package(State, Repo, App, Args) ->
    assert_valid_app(State, App),
    Package = create_package(State, Repo, App),
    maybe_print_checkouts_warnings(App, Package),
    print_package_info(Package, Repo),
    maybe_say_coc(Repo),
    MaybeCheckoutWarnings = maybe_checkout_warnings(Package),
    case maybe_prompt(Args, "Proceed" ++ MaybeCheckoutWarnings ++ "?") of
        proceed ->
            HexOpts = hex_opts(Args),
            #{tarball := Tarball, name := Name, version := Version} = Package,
            case Args of
                #{dry_run := true} ->
                    rebar_api:info("--dry-run enabled : will not publish package.", []),
                    {dry_run, Repo};
                _ ->
                    Auth = publish_auth(Repo, Name),
                    case hex_cli_auth:with_api(write, rebar3_hex_config:to_hex_config(Auth), fun(Config) ->
                        rebar3_hex_client:publish(Config, Tarball, HexOpts)
                    end) of
                        {ok, #{<<"status">> := <<"staged">>} = Staged} ->
                            print_staged("Package", Staged, Tarball),
                            {{staged, Name, Staged}, Auth};
                        {ok, _Res} ->
                            rebar_api:info("Published ~ts ~ts", [Name, Version]),
                            {published, Auth};
                        Error ->
                            ?RAISE({publish_package, Name, Version, Error})
                    end
            end;
        abort ->
            rebar3_hex_io:say("Goodbye..."),
            abort
    end.

create_package(State, Repo, App) ->
    case rebar3_hex_build:create_package(State, Repo, App) of
        {ok, Package} ->
            Package;
        Err ->
            ?RAISE({create_package, Err})
    end.

print_package_info(Package, #{name := RepoName} = _Repo) ->
    #{metadata := Meta, files := Files, deps := Deps, name := Name, version := Version} = Package,
    rebar3_hex_io:say("Publishing ~ts ~ts to ~ts", [Name, Version, RepoName]),
    rebar3_hex_io:say("  Description: ~ts", [rebar_utils:to_list(maps:get(<<"description">>, Meta, <<"">>))]),
    rebar3_hex_io:say("  Dependencies:~n    ~ts", [format_deps(Deps)]),
    rebar3_hex_io:say("  Included files:~n    ~ts", [string:join([F || {F, _} <- Files], "\n    ")]),
    rebar3_hex_io:say("  Licenses: ~ts", [format_licenses(maps:get(<<"licenses">>, Meta, []))]),
    rebar3_hex_io:say("  Links:~n    ~ts", [format_links(maps:get(<<"links">>, Meta, []))]),
    rebar3_hex_io:say("  Build tools: ~ts", [format_build_tools(maps:get(<<"build_tools">>, Meta))]).

format_build_tools(BuildTools) ->
    string:join([io_lib:format("~ts", [Tool]) || Tool <- BuildTools], ", ").

format_deps(Deps) ->
    Res = [format_dep(N, M) || {N, M} <- Deps],
    string:join(Res, "\n    ").

format_dep(N, #{<<"requirement">> := V, <<"optional">> := true}) ->
    rebar_utils:to_list(<<N/binary, " ", V/binary, " (optional)">>);
format_dep(N, #{<<"requirement">> := V}) ->
    rebar_utils:to_list(<<N/binary, " ", V/binary>>).

format_licenses(Licenses) ->
    string:join([rebar_utils:to_list(L) || L <- Licenses], ", ").

format_links(Links) ->
    Links1 = maps:to_list(Links),
    LinksList = [lists:flatten([rebar_utils:to_list(Name), ": ", rebar_utils:to_list(Url)]) || {Name, Url} <- Links1],
    string:join(LinksList, "\n    ").

%% if publishing to the public repo or to a private organization link to the code of conduct
maybe_say_coc(#{repo_name := <<"hexpm">>, repo_organization := undefined}) ->
    rebar3_hex_io:say("Be aware, you are publishing to the public Hexpm repository.", []),
    rebar3_hex_io:say("Before publishing, please read Hex CoC: https://hex.pm/policies/codeofconduct", []);
maybe_say_coc(#{repo_name := <<"hexpm">>}) ->
    rebar3_hex_io:say("Before publishing, please read Hex CoC: https://hex.pm/policies/codeofconduct", []);
maybe_say_coc(_) ->
    ok.

maybe_checkout_warnings(#{has_checkouts := false}) -> "";
maybe_checkout_warnings(#{has_checkouts := true}) -> " (with warnings)".

maybe_print_checkouts_warnings(_App, #{has_checkouts := false}) -> ok;
maybe_print_checkouts_warnings(App, #{has_checkouts := true}) ->
        AppDir = rebar_app_info:dir(App),
        Checkouts = filename:join(AppDir, "_checkouts"),
        rebar_log:log(warn, "~p directory found; this might interfere with publishing", [Checkouts]).

maybe_prompt(#{yes := true}, _Message) ->
    proceed;

maybe_prompt(_Args, Message) ->
    case rebar3_hex_io:ask(Message, boolean, "Y") of
        true ->
            proceed;
        _ ->
            abort
    end.

maybe_warn_about_doc_config(State, Repo) ->
    case rebar3_hex_build:doc_opts(State, Repo) of
        undefined -> 
            Warning = "No doc provider configuration was found, therefore docs can not be published.~n~n"
                      "You may resolve this by adding a doc provider property to your projects hex config.~n~n"
                      "To configure rebar3_ex_doc as your doc provider (recommended but requires >= OTP 24) ~n~n"
                      "Add the following configuration to your rebar.config : ~n~n"
                      "{project_plugins, [rebar3_ex_doc]}.~n~n"
                      "{hex, [{doc, ex_doc}]}.~n~n"
                      "~s~n"
                      "~10.s~s~n"
                      "~10.s~s~n"
                      "~10.s~s~n~n"
                      "Alternatively if using OTP < 24 or you prefer edoc, add the following to your rebar.config :~n~n"
                      "{hex, [{doc, edoc}]}.~n~n"
                      "If you always intend to publish packages without docs and wish to silence this warning "
                      "you should use : ~n~nrebar3 hex publish package~n~n"
                      "Note : In version 7.1 this warning will be treated as an error~n",
                      rebar_api:warn(Warning, [
                                               "{ex_doc, [", 
                                               " ", 
                                               "{source_url, <<\"https://github.com/namespace/your_app\">>},",
                                               " ",
                                               "{extras, [<<\"README.md\">>, <<\"LICENSE.md\">>]},",
                                               " ",
                                               "{main, <<\"readme\">>}]}."
                                              ]
                                    );
        _ -> 
            ok
    end.

hex_opts(Opts) ->
    lists:filter(fun({replace, _}) -> true;
                    ({_,_}) -> false
                 end,
                 maps:to_list(Opts)).

%%% ===================================================================
%%% doc publishing and related functions
%%% ===================================================================

publish_docs(State, Repo, App, Args) ->
    {Result, Auth} = do_publish_docs(State, Repo, undefined, App, Args),
    finish_publish(Result, Repo, Auth, Args),
    {ok, State}.

%% Auth is the repo config from the package publish, or undefined when only
%% the docs are published.
do_publish_docs(State, Repo, Auth, App, Args) ->
    case create_docs(State, Repo, App, Args) of
        #{tarball := Tar, name := Name, version := Vsn} ->
            case Args of
                #{dry_run := true} ->
                    rebar_api:info("--dry-run enabled : will not publish docs.", []),
                    {dry_run, Repo};
                _ ->
                    DocsAuth = docs_auth(Repo, Auth, Name),
                    case hex_cli_auth:with_api(write, rebar3_hex_config:to_hex_config(DocsAuth), fun(Config) ->
                        rebar3_hex_client:publish_docs(Config, Name, Vsn, Tar)
                    end) of
                        {ok, #{<<"status">> := <<"staged">>} = Staged} ->
                            print_staged("Documentation", Staged, Tar),
                            {{staged, Name, Staged}, DocsAuth};
                        {ok, _} ->
                            rebar_api:info("Published docs for ~ts ~ts", [Name, Vsn]),
                            {published, DocsAuth};
                        Reason ->
                            ?RAISE({publish_docs, Name, Vsn, Reason})
                    end
            end;
        ok ->
            {no_docs, Repo}
    end.

docs_auth(Repo, undefined, Name) ->
    publish_auth(Repo, Name);
docs_auth(_Repo, Auth, _Name) ->
    Auth.

%%% ===================================================================
%%% Workload Identity
%%% ===================================================================

%% Returns Repo with a token scoped to the package when the job can
%% authenticate with a workload identity. Configured credentials take
%% precedence, and then Repo is returned unchanged.
publish_auth(Repo, Name) ->
    Scope = workload_identity_scope(Repo, Name),
    case hex_cli_auth:workload_identity_auth(rebar3_hex_config:to_hex_config(Repo), Scope) of
        {ok, ApiKey} ->
            rebar_api:info("Authenticated with Workload Identity", []),
            Repo#{api_key => ApiKey};
        none ->
            Repo;
        {error, Reason} ->
            ?RAISE({workload_identity, Scope, Reason})
    end.

workload_identity_scope(#{repo_organization := Org}, Name) when is_binary(Org) ->
    <<"package:", Org/binary, "/", Name/binary>>;
workload_identity_scope(_Repo, Name) ->
    <<"package:hexpm/", Name/binary>>.

describe_workload_identity_error({oidc_audience_failed, Response}, _Scope) ->
    "could not fetch the OIDC audience from Hex: " ++ describe_response(Response);
describe_workload_identity_error({oidc_audience_not_allowed, Audience}, _Scope) ->
    io_lib:format("Hex advertised the OIDC audience \"~ts\" instead of the configured audience, "
                  "so no OIDC token was requested from GitHub Actions", [printable(Audience)]);
describe_workload_identity_error({token_exchange_failed, Response}, Scope) ->
    io_lib:format("Hex did not grant a token for ~ts: ~ts", [Scope, describe_response(Response)]);
describe_workload_identity_error({oidc_token_request_failed, Status}, _Scope) ->
    io_lib:format("GitHub Actions refused to issue an OIDC token (HTTP ~b)", [Status]);
describe_workload_identity_error({oidc_token_unavailable, Reason}, _Scope) ->
    io_lib:format("could not request an OIDC token from GitHub Actions: ~tp", [Reason]);
describe_workload_identity_error(oidc_token_missing, _Scope) ->
    "GitHub Actions answered without an OIDC token";
describe_workload_identity_error(json_unavailable, _Scope) ->
    "reading the OIDC token requires Erlang/OTP 27 or later";
describe_workload_identity_error(Reason, _Scope) ->
    io_lib:format("~tp", [Reason]).

describe_response({ok, {Status, _Headers, #{<<"error">> := Error} = Body}}) ->
    case maps:get(<<"error_description">>, Body, undefined) of
        Description when is_binary(Description) ->
            io_lib:format("~ts: ~ts (HTTP ~b)", [printable(Error), printable(Description), Status]);
        _ ->
            io_lib:format("~ts (HTTP ~b)", [printable(Error), Status])
    end;
describe_response({ok, {Status, _Headers, #{<<"message">> := Message}}}) ->
    io_lib:format("~ts (HTTP ~b)", [printable(Message), Status]);
describe_response({ok, {Status, _Headers, _Body}}) ->
    io_lib:format("HTTP ~b", [Status]);
describe_response({error, Reason}) ->
    io_lib:format("~tp", [Reason]).

%%% ===================================================================
%%% Staged publishing
%%% ===================================================================

print_staged(Kind, Staged, Tarball) ->
    Url = printable(maps:get(<<"html_url">>, Staged, <<>>)),
    Expiry = printable(maps:get(<<"expires_at">>, Staged, <<>>)),
    Checksum = binary:encode_hex(crypto:hash(sha256, Tarball), lowercase),
    rebar_api:info("~ts staged for approval at ~ts (expires at ~ts)", [Kind, Url, Expiry]),
    rebar_api:info("~ts SHA-256: ~ts", [Kind, Checksum]).

%% Hex.pm may stage the docs into the release staged by the package publish.
%% Then one approval covers both, as long as the release did not change in
%% between.
finish_combined_publish({staged, _, Package}, {staged, _, #{<<"kind">> := <<"release">>} = Docs} = DocsResult,
                        Repo, Auth, Args) ->
    case maps:get(<<"checksum">>, Package, undefined) =:= maps:get(<<"checksum">>, Docs, undefined) of
        true ->
            finish_publish(DocsResult, Repo, Auth, Args);
        false ->
            ?RAISE(staged_release_changed_before_docs)
    end;
finish_combined_publish({staged, _, _} = PackageResult, {staged, _, _} = DocsResult, Repo, Auth, Args) ->
    finish_publish(PackageResult, Repo, Auth, Args),
    finish_publish(DocsResult, Repo, Auth, Args);
finish_combined_publish(_PackageResult, {staged, _, _} = DocsResult, Repo, Auth, Args) ->
    finish_publish(DocsResult, Repo, Auth, Args);
finish_combined_publish(PackageResult, _DocsResult, Repo, Auth, Args) ->
    finish_publish(PackageResult, Repo, Auth, Args).

finish_publish({staged, Name, Staged}, Repo, Auth, #{wait := true}) ->
    rebar3_hex_io:open_url(maps:get(<<"html_url">>, Staged, <<>>)),
    rebar_api:info("Waiting for approval...", []),
    wait_for_approval(Staged, Name, Repo, Auth);
finish_publish(_Result, _Repo, _Auth, _Args) ->
    ok.

%% The approval checksum binds the approval to the release staged by this
%% publish, so an approval of a later restage does not count.
wait_for_approval(Staged, Name, Repo, Auth) ->
    Checksum = maps:get(<<"approval_checksum">>, Staged, undefined),
    {Result, Auth1} = read_staged(maps:get(<<"url">>, Staged, <<>>), Name, Repo, Auth),
    case Result of
        {ok, {200, _, #{<<"approval_checksum">> := Checksum, <<"status">> := Status}}} ->
            case Status of
                <<"approved">> ->
                    rebar_api:info("Publish approved", []);
                <<"staged">> ->
                    timer:sleep(?STAGED_POLL_INTERVAL),
                    wait_for_approval(Staged, Name, Repo, Auth1);
                _ ->
                    ?RAISE({staged_release, Status})
            end;
        {ok, {200, _, _}} ->
            ?RAISE(staged_release_changed);
        Other ->
            ?RAISE({staged_release_status, Other})
    end.

%% A workload identity token has no refresh token, so hex_cli_auth answers an
%% expired one with token_refresh_failed. Only the publish can renew it.
read_staged(Url, Name, Repo, Auth) ->
    case {get_staged(Url, Auth), Auth =/= Repo} of
        {{ok, {401, _, _}}, true} ->
            renew_and_read_staged(Url, Name, Repo);
        {{error, {auth_error, token_refresh_failed}}, true} ->
            renew_and_read_staged(Url, Name, Repo);
        {Result, _} ->
            {Result, Auth}
    end.

renew_and_read_staged(Url, Name, Repo) ->
    Auth = publish_auth(Repo, Name),
    {get_staged(Url, Auth), Auth}.

%% hex_core joins request paths to the configured API URL, so the status URL
%% from the publish response must be under it.
get_staged(Url, #{api_url := ApiUrl} = Auth) ->
    case string:prefix(Url, <<ApiUrl/binary, "/">>) of
        nomatch ->
            {error, {staged_url_outside_api, Url}};
        Path ->
            hex_cli_auth:with_api(read, rebar3_hex_config:to_hex_config(Auth), fun(Config) ->
                hex_api:get(Config, Path)
            end, [{auth_inline, false}])
    end.

printable(Value) when is_binary(Value) ->
    [C || <<C>> <= Value, C >= 32, C =< 126];
printable(Value) ->
    printable(rebar_utils:to_binary(Value)).

create_docs(State, Repo, App, Args) ->
    case rebar3_hex_build:create_docs(State, Repo, App, Args) of
        {ok, Docs} ->
            Docs;
        {error, no_doc_config} ->
            rebar_api:warn("No documentation provider was configured, docs will not be generated.", []);
        Err ->
            ?RAISE({create_docs, Err})
    end.

%%% ===================================================================
%%% package and doc reversion functions
%%% ===================================================================

revert_package(State, Repo, AppName, Vsn, Yes) ->
    BinAppName = rebar_utils:to_binary(AppName),
    BinVsn = rebar_utils:to_binary(Vsn),
    assert_valid_version_arg(BinVsn),
    case hex_cli_auth:with_api(write, rebar3_hex_config:to_hex_config(Repo), fun(Config) ->
        rebar3_hex_client:delete_release(Config, BinAppName, BinVsn)
    end) of
        {ok, _} ->
            rebar_api:info("Successfully deleted package ~ts ~ts", [AppName, Vsn]),
            maybe_delete_tag(State, Vsn, Yes);
        Reason ->
            ?RAISE({revert_package, BinAppName, BinVsn, Reason})
    end.

%% When --yes is given we run non-interactively and honor the prompt's default
%% ("N"), keeping the tag.
maybe_delete_tag(State, _Vsn, true) ->
    {ok, State};
maybe_delete_tag(State, Vsn, false) ->
    Prompt = io_lib:format("Also delete tag v~ts?", [Vsn]),
    case rebar3_hex_io:ask(Prompt, boolean, "N") of
        true ->
            rebar_utils:sh(io_lib:format("git tag -d v~ts", [Vsn]), []),
            {ok, State};
        _ ->
            {ok, State}
    end.

revert_docs(State, Repo, AppName, Vsn) ->
    BinAppName = rebar_utils:to_binary(AppName),
    BinVsn = rebar_utils:to_binary(Vsn),
    assert_valid_version_arg(BinVsn),
    case hex_cli_auth:with_api(write, rebar3_hex_config:to_hex_config(Repo), fun(Config) ->
        rebar3_hex_client:delete_docs(Config, BinAppName, BinVsn)
    end) of
        {ok, _} ->
            rebar_api:info("Successfully deleted docs for ~ts ~ts", [AppName, Vsn]),
            {ok, State};
        Reason ->
            ?RAISE({revert_docs, BinAppName, BinVsn, Reason})
    end.

%% ===================================================================
%% General purpose helpers
%% ===================================================================

assert_valid_app(State, App) ->
    Name = rebar_app_info:name(App),
    Version = rebar_app_info:original_vsn(App),
    ResolvedVersion = rebar_utils:vcs_vsn(App, Version, State),
    {application, _, AppDetails} = rebar3_hex_file:update_app_src(App, ResolvedVersion),
    Deps = rebar_state:get(State, {locks, default}, []),
    AppData = #{name => Name, version => ResolvedVersion, details => AppDetails, deps => Deps},
    case rebar3_hex_app:validate(AppData) of
        ok ->
            {ok, State};
       {error, #{warnings := Warnings, errors := Errors}} ->
            lists:foreach(fun(W) -> rebar_log:log(warn, format_error(W), []) end, Warnings),
            case Errors of
                [] ->
                    {ok, State};
                Errs ->
                    ?RAISE({validation_errors, Errs})
            end
    end.

assert_valid_version_arg(Vsn) ->
    case verl:parse(Vsn) of
        {ok, _} ->
            ok;
        _ ->
            ?RAISE({invalid_semver_arg, Vsn})
    end.

errors_to_string(Value) when is_binary(Value) ->
    Value;
errors_to_string(Map) when is_map(Map) ->
    errors_to_string(maps:to_list(Map));
errors_to_string({<<"inserted_at">>, E}) ->
    lists:flatten(io_lib:format("Inserted At: ~s~n", [E]));
errors_to_string({<<"requirements">>,  Rs}) ->
    lists:flatten(["Requirements could not be computed\n",
                  [io_lib:format("~s\n~20.20c\n~s\n",[P,$-, R]) || {P, R} <- maps:to_list(Rs)]]);
errors_to_string({Key, Value}) ->
    io_lib:format("~s: ~s", [Key, errors_to_string(Value)]);
errors_to_string(Errors) when is_list(Errors) ->
    lists:flatten([io_lib:format("~s", [errors_to_string(Values)]) || Values <- Errors]).

help(app) ->
    "Specifies the app to use with the publish command, currently only utilized for publish and revert operations"
    "Note that the app switch and value only have to be provided if you are publishing within an umbrella.";
help(dry_run) ->
    "Generates docs (if configured) but does not publish the docs. Useful for inspecting docs before publishing.";
help(revert) ->
    "Revert given version, if the last version is reverted the package is removed";
help(replace) ->
    "Allows overwriting an existing package version if it exists. Private "
    "packages can always be overwritten, publicpackages can only be "
    "overwritten within one hour after they were initially published.";
help(wait) ->
    "Opens the approval URL and waits for the staged release to be approved";
help(yes) ->
    "Publishes the package without any confirmation prompts".

maybe_warn_about_single_app_args(#{args := #{app := AppName}, apps := [_]}) when AppName =/= undefined ->
    rebar_api:error("--app switch has no effect in single app projects", []);
maybe_warn_about_single_app_args(_) -> ok.

support() ->
    "Publishes a new version of a package with options to revert and replace existing packages~n~n"
    "Supported command combinations:~n~n"
    "  rebar3 hex publish~n~n"
    "  rebar3 hex publish package~n~n"
    "  rebar3 hex publish --yes~n~n"
    "  rebar3 hex publish package~n~n"
    "  rebar3 hex publish docs~n~n"
    "  rebar3 hex publish --dry-run~n~n"
    "  rebar3 hex publish --repo <repo>~n~n"
    "  rebar3 hex publish --repo <repo> --yes~n~n"
    "  rebar3 hex publish --revert <version>~n~n"
    "  rebar3 hex publish --revert <version> --yes~n~n"
    "  rebar3 hex publish --revert <version> --app <app>~n~n"
    "  rebar3 hex publish --revert <version> --app <app> --yes~n~n"
    "  rebar3 hex publish --replace~n~n"
    "  rebar3 hex publish --replace --yes~n~n"
    "  rebar3 hex publish --wait~n~n"
    "Argument descriptions:~n~n"
    "  <repo>    - a valid repository, only required when multiple repositories are configured~n~n"
    "  <version> - a valid version string, currently only utilized with --revert switch~n~n".

