-module(rebar3_kura_setup).
-moduledoc """
`rebar3 kura setup`: checks that kura is a dependency, writes a repo module
(`APPNAME_repo.erl`, or `--name`), creates `src/migrations/`, checks the
provider hook and prints the remaining manual steps.
""".

-export([init/1, do/1, format_error/1]).
-export([render_repo/2]).

-ifdef(TEST).
-export([missing_dep_hint/0]).
-endif.

-define(PROVIDER, setup).
-define(NAMESPACE, kura).
-define(DEPS, [{default, app_discovery}]).

-doc false.
init(State) ->
    Provider = providers:create([
        {name, ?PROVIDER},
        {namespace, ?NAMESPACE},
        {module, ?MODULE},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 kura setup --name my_app_db"},
        {opts, [
            {name, $n, "name", string, "Repo module name (default: APPNAME_repo)"}
        ]},
        {short_desc, "Set up Kura in your project"},
        {desc,
            "Checks prerequisites, generates a repo module, creates the migrations directory,\n"
            "and prints remaining manual steps."}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc false.
do(State) ->
    {Args, _} = rebar_state:command_parsed_args(State),
    App =
        case rebar_state:current_app(State) of
            undefined ->
                case rebar_state:project_apps(State) of
                    [A | _] -> A;
                    [] -> rebar_api:abort("No application found", [])
                end;
            A ->
                A
        end,
    AppDir = rebar_app_info:dir(App),
    AppName = binary_to_list(rebar_app_info:name(App)),
    ModName =
        case proplists:get_value(name, Args) of
            undefined -> AppName ++ "_repo";
            N -> N
        end,

    rebar_api:info("~n==> Setting up Kura for ~s~n", [AppName]),

    %% Step 1: Check kura dependency
    check_kura_dep(State, AppDir),

    %% Step 2: Generate repo module
    generate_repo(AppDir, ModName, AppName, rebar3_kura_compile:erlfmt_opts(State)),

    %% Step 3: Create migrations directory
    create_migrations_dir(AppDir),

    %% Step 4: Check provider hook
    check_provider_hook(AppDir),

    %% Step 5: Print remaining manual steps
    print_next_steps(AppName, ModName),

    {ok, State}.

-doc false.
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%%====================================================================
%% Setup steps
%%====================================================================

check_kura_dep(State, AppDir) ->
    %% all_deps only sees fetched deps; also check rebar.config directly
    AllDeps = rebar_state:all_deps(State),
    case [D || D <- AllDeps, rebar_app_info:name(D) =:= <<"kura">>] of
        [_] ->
            rebar_api:info("[ok] kura dependency found", []);
        [] ->
            case has_kura_in_config(AppDir) of
                true ->
                    rebar_api:info("[ok] kura dependency declared in rebar.config", []);
                false ->
                    rebar_api:info(missing_dep_hint(), [])
            end
    end.

missing_dep_hint() ->
    "[!!] kura not found in deps. Add kura and a backend to rebar.config:~n"
    "     {deps, [{kura, \"~~> 2.31\"}, {kura_postgres, \"~~> 1.2\"}]}.".

has_kura_in_config(AppDir) ->
    ConfigFile = filename:join(AppDir, "rebar.config"),
    case file:consult(ConfigFile) of
        {ok, Terms} ->
            Deps = proplists:get_value(deps, Terms, []),
            lists:any(fun is_kura_dep/1, Deps);
        _ ->
            false
    end.

is_kura_dep(kura) -> true;
is_kura_dep({kura, _}) -> true;
is_kura_dep({kura, _, _}) -> true;
is_kura_dep(_) -> false.

generate_repo(AppDir, ModName, AppName, FmtOpts) ->
    FileName = filename:join([AppDir, "src", ModName ++ ".erl"]),
    case filelib:is_regular(FileName) of
        true ->
            rebar_api:info("[ok] ~s already exists, skipping", [ModName]);
        false ->
            Content = rebar3_kura_compile:format_source(render_repo(ModName, AppName), FmtOpts),
            ok = file:write_file(FileName, Content),
            rebar_api:info("[ok] generated ~s", [FileName])
    end.

create_migrations_dir(AppDir) ->
    MigDir = filename:join([AppDir, "src", "migrations"]),
    case filelib:is_dir(MigDir) of
        true ->
            rebar_api:info("[ok] src/migrations/ already exists", []);
        false ->
            case file:make_dir(MigDir) of
                ok ->
                    rebar_api:info("[ok] created src/migrations/", []);
                {error, eexist} ->
                    rebar_api:info("[ok] src/migrations/ already exists", [])
            end
    end.

check_provider_hook(AppDir) ->
    ConfigFile = filename:join(AppDir, "rebar.config"),
    case file:consult(ConfigFile) of
        {ok, Terms} ->
            Hooks = proplists:get_value(provider_hooks, Terms, []),
            PreHooks = proplists:get_value(pre, Hooks, []),
            case lists:member({compile, {kura, compile}}, PreHooks) of
                true ->
                    rebar_api:info("[ok] provider hook configured", []);
                false ->
                    rebar_api:info(
                        "[!!] provider hook missing. Add to rebar.config:~n"
                        "     {provider_hooks, [{pre, [{compile, {kura, compile}}]}]}.",
                        []
                    )
            end;
        _ ->
            rebar_api:info(
                "[!!] could not read rebar.config to check provider hooks", []
            )
    end.

print_next_steps(AppName, ModName) ->
    rebar_api:info(
        "~n"
        "--- Next steps ---~n"
        "~n"
        "1. Add a backend to rebar.config deps (kura 2.x split the backend~n"
        "   into separate packages):~n"
        "~n"
        "   {kura_postgres, \"~~> 1.1\"}~n"
        "~n"
        "   List it in your .app.src `applications` after kura. The driver~n"
        "   (minato) comes with it and starts itself - nothing to order by~n"
        "   hand.~n"
        "~n"
        "2. Add the provider hook to rebar.config:~n"
        "~n"
        "   {provider_hooks, [~n"
        "       {pre, [{compile, {kura, compile}}]}~n"
        "   ]}.~n"
        "~n"
        "3. Add database config to config/sys.config:~n"
        "~n"
        "   [{kura, [~n"
        "       {repos, #{~n"
        "           ~s => #{~n"
        "               backend   => kura_backend_postgres,~n"
        "               host      => \"localhost\",~n"
        "               port      => 5432,~n"
        "               database  => \"~s_dev\",~n"
        "               user      => \"postgres\",~n"
        "               password  => \"postgres\",~n"
        "               pool_size => 10~n"
        "           }~n"
        "       }}~n"
        "   ]}].~n"
        "~n"
        "   The {repos, #{...}} map is the kura 2.x form - single-repo today,~n"
        "   forward-compatible if you add a second backend later (e.g. SQLite~n"
        "   for analytics).~n"
        "~n"
        "4. Run migrations on app startup (kura starts the pool for you):~n"
        "~n"
        "   kura_migrator:migrate(~s),~n"
        "~n"
        "5. Create a schema in src/schemas/:~n"
        "~n"
        "   -module(my_schema).~n"
        "   -behaviour(kura_schema).~n"
        "   -include_lib(\"kura/include/kura.hrl\").~n"
        "   -export([table/0, fields/0]).~n"
        "~n"
        "   table() -> ~~\"my_table\".~n"
        "   fields() -> [~n"
        "       #kura_field{name = id, type = id, primary_key = true},~n"
        "       #kura_field{name = name, type = string}~n"
        "   ].~n"
        "~n"
        "6. Run `rebar3 compile` — migrations will be auto-generated.~n",
        [ModName, AppName, ModName]
    ).

%%====================================================================
%% Repo rendering
%%====================================================================

-doc false.
render_repo(ModName, AppName) ->
    io_lib:format(
        "-module(~s).~n"
        "-behaviour(kura_repo).~n"
        "~n"
        "-export([~n"
        "    otp_app/0,~n"
        "    all/1,~n"
        "    get/2,~n"
        "    get_by/2,~n"
        "    one/1,~n"
        "    insert/1,~n"
        "    insert/2,~n"
        "    update/1,~n"
        "    delete/1,~n"
        "    insert_all/2,~n"
        "    update_all/2,~n"
        "    delete_all/1,~n"
        "    preload/3,~n"
        "    transaction/1,~n"
        "    multi/1,~n"
        "    query/2,~n"
        "    exists/1,~n"
        "    reload/2,~n"
        "    insert_all/3~n"
        "]).~n"
        "~n"
        "otp_app() -> ~s.~n"
        "~n"
        "all(Q) -> kura_repo_worker:all(?MODULE, Q).~n"
        "get(Schema, Id) -> kura_repo_worker:get(?MODULE, Schema, Id).~n"
        "get_by(Schema, Clauses) -> kura_repo_worker:get_by(?MODULE, Schema, Clauses).~n"
        "one(Q) -> kura_repo_worker:one(?MODULE, Q).~n"
        "insert(CS) -> kura_repo_worker:insert(?MODULE, CS).~n"
        "insert(CS, Opts) -> kura_repo_worker:insert(?MODULE, CS, Opts).~n"
        "update(CS) -> kura_repo_worker:update(?MODULE, CS).~n"
        "delete(CS) -> kura_repo_worker:delete(?MODULE, CS).~n"
        "insert_all(Schema, Entries) -> kura_repo_worker:insert_all(?MODULE, Schema, Entries).~n"
        "update_all(Q, Updates) -> kura_repo_worker:update_all(?MODULE, Q, Updates).~n"
        "delete_all(Q) -> kura_repo_worker:delete_all(?MODULE, Q).~n"
        "preload(Schema, Records, Assocs) -> kura_repo_worker:preload(?MODULE, Schema, Records, Assocs).~n"
        "transaction(Fun) -> kura_repo_worker:transaction(?MODULE, Fun).~n"
        "multi(Multi) -> kura_repo_worker:multi(?MODULE, Multi).~n"
        "query(SQL, Params) -> kura_repo_worker:query(?MODULE, SQL, Params).~n"
        "exists(Q) -> kura_repo_worker:exists(?MODULE, Q).~n"
        "reload(Schema, Record) -> kura_repo_worker:reload(?MODULE, Schema, Record).~n"
        "insert_all(Schema, Entries, Opts) -> kura_repo_worker:insert_all(?MODULE, Schema, Entries, Opts).~n",
        [ModName, AppName]
    ).
