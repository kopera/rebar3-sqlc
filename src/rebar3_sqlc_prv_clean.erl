-module(rebar3_sqlc_prv_clean).
-export([
    init/1,
    do/1,
    format_error/1
]).

-define(NAMESPACE, sqlc).
-define(PROVIDER, clean).
-define(DEPS, [{default, app_discovery}]).


-spec init(State) -> State when
    State :: rebar_state:t().
init(State) ->
    rebar_state:add_provider(State, providers:create([
        {namespace, ?NAMESPACE},
        {name, ?PROVIDER},
        {module, ?MODULE},
        {bare, false},
        {deps, ?DEPS},
        {example, "rebar3 sqlc clean"},
        {opts, []},
        {short_desc, "Delete the Erlang modules generated from SQL modules"},
        {desc, "Delete the Erlang modules generated from SQL modules"}
    ])).


-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    Apps = case rebar_state:current_app(State) of
        undefined -> rebar_state:project_apps(State);
        App -> [App]
    end,
    lists:foreach(fun clean_app/1, Apps),
    {ok, State}.


clean_app(App) ->
    AppDir = rebar_app_info:dir(App),
    lists:foreach(fun (SourceDir0) ->
        SourceDir = filename:join(AppDir, SourceDir0),
        rebar_api:debug("Cleaning sqlc in dir: ~s", [SourceDir]),
        Sources = rebar_utils:find_files(SourceDir, "^(?!\\._).*\\.sql$", true),
        rebar_file_utils:delete_each([filename:rootname(Source) ++ ".erl" || Source <- Sources])
    end, rebar_dir:all_src_dirs(rebar_app_info:opts(App), ["src"], [])).


-spec format_error(dynamic()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).
