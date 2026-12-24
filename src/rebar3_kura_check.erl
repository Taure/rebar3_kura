-module(rebar3_kura_check).
-moduledoc """
Compile-time gate that fails the build when declared schemas have
drifted from the migration history.

The runtime sibling, `kura_schema_verify:verify/1,2`, catches drift
in production. This provider catches it earlier — at PR review time
in CI — by computing the same diff `kura compile` would compute and
exiting non-zero if anything is missing.

```sh
rebar3 kura check       # exit 1 with a drift report, or 0 if clean
```

Run it in CI before anything that compiles the project. The
`{pre, [{compile, {kura, compile}}]}` hook writes the missing migration
during `rebar3 compile` (and `eunit`, `ct`, `dialyzer`, ...), so a check
that runs after a compile reports no drift. Anybody who edits a schema
without committing the migration gets a red build instead of a silent
landmine.
""".

-export([init/1, do/1, format_error/1]).

-ifdef(TEST).
-export([describe_op/1]).
-endif.

-define(PROVIDER, check).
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
        {example, "rebar3 kura check"},
        {opts, []},
        {short_desc, "Fail if schemas have drifted from migrations"},
        {desc,
            "Compares declared kura_schema modules against existing migrations, "
            "without generating new files. Exits non-zero if drift is detected. "
            "Intended as a CI gate, paired with `rebar3 kura compile` for the "
            "actual fix."}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc false.
do(State) ->
    Apps =
        case rebar_state:current_app(State) of
            undefined -> rebar_state:project_apps(State);
            AppInfo -> [AppInfo]
        end,
    rebar3_kura_compile:ensure_code_path(State),
    case check_apps(Apps, []) of
        [] ->
            rebar_api:info("kura: no schema drift", []),
            {ok, State};
        Drift ->
            report_drift(Drift),
            {error, format_error(schema_drift)}
    end.

-doc false.
format_error(schema_drift) ->
    "schema drift detected — run `rebar3 kura compile` to generate the "
    "missing migration, then commit the result";
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%%====================================================================
%% Internal
%%====================================================================

check_apps([], Acc) ->
    Acc;
check_apps([AppInfo | Rest], Acc) ->
    AppName = rebar_app_info:name(AppInfo),
    case check_app(AppInfo) of
        none -> check_apps(Rest, Acc);
        {drift, UpOps, DownOps} -> check_apps(Rest, [{AppName, UpOps, DownOps} | Acc])
    end.

check_app(AppInfo) ->
    AppDir = rebar_app_info:dir(AppInfo),
    SrcDir = filename:join(AppDir, "src"),
    MigDir = filename:join(SrcDir, "migrations"),
    SchemaFiles = rebar3_kura_compile:find_schema_files(SrcDir, MigDir),
    MigFiles = rebar3_kura_compile:find_migration_files(MigDir),
    CompileOpts = rebar3_kura_compile:compile_opts(AppInfo),
    {SchemaMods, MigMods} = rebar3_kura_compile:compile_all(
        SchemaFiles, MigFiles, CompileOpts
    ),
    AllLoaded = SchemaMods ++ MigMods,
    try
        DbState = kura_schema_diff:build_db_state(MigMods),
        rebar3_kura_compile:report_unreplayed(kura_schema_diff:unreplayed_executes(DbState)),
        DesiredState = kura_schema_diff:build_desired_state(SchemaMods),
        rebar3_kura_compile:report_embedded(kura_schema_diff:embedded_schemas(DesiredState)),
        report_unsupported(kura_schema_diff:unsupported_schemas(DesiredState)),
        case kura_schema_diff:diff(DbState, DesiredState) of
            {[], []} -> none;
            {UpOps, DownOps} -> {drift, UpOps, DownOps}
        end
    catch
        error:{kura_schema_diff, Reason} ->
            rebar_api:abort("kura: ~ts", [kura_schema_diff:format_error(Reason)])
    after
        rebar3_kura_compile:cleanup(AllLoaded)
    end.

%% A schema the generator cannot express is skipped, not fatal: aborting here
%% would make every other table in the application uncheckable for as long as
%% the unsupported schema exists, which is forever.
report_unsupported([]) ->
    ok;
report_unsupported([{_Mod, Reason} | Rest]) ->
    rebar_api:warn(
        "kura: schema not checked - ~ts", [kura_schema_diff:format_error(Reason)]
    ),
    report_unsupported(Rest).

report_drift(Drift) ->
    rebar_api:info("kura: schema drift detected — see below", []),
    report_drift_loop(Drift).

report_drift_loop([]) ->
    ok;
report_drift_loop([{AppName, UpOps, _DownOps} | Rest]) ->
    rebar_api:info("kura: ~s has ~p missing migration op(s):", [AppName, length(UpOps)]),
    report_ops(UpOps),
    report_drift_loop(Rest).

report_ops([]) ->
    ok;
report_ops([Op | Rest]) ->
    rebar_api:info("  - ~s", [describe_op(Op)]),
    report_ops(Rest).

describe_op({create_table, Table, _Cols}) ->
    io_lib:format("missing CREATE TABLE \"~s\"", [Table]);
describe_op({create_table, Table, _Cols, _Constraints}) ->
    io_lib:format("missing CREATE TABLE \"~s\"", [Table]);
describe_op({drop_table, Table}) ->
    io_lib:format("schema removed table \"~s\" but no DROP TABLE migration", [Table]);
describe_op({alter_table, Table, AlterOps}) ->
    io_lib:format("missing ALTER TABLE \"~s\" (~p ops)", [Table, length(AlterOps)]);
describe_op({create_index, Table, Cols, Opts}) ->
    io_lib:format(
        "missing CREATE ~sINDEX on \"~s\" (~s)",
        [unique_word(maps:get(unique, Opts, false)), Table, format_cols(Cols)]
    );
describe_op({create_index, Name, Table, Cols, Opts}) ->
    io_lib:format(
        "missing CREATE ~sINDEX \"~s\" on \"~s\" (~s)",
        [unique_word(lists:member(unique, Opts)), Name, Table, format_cols(Cols)]
    );
describe_op({drop_index, Name}) ->
    io_lib:format("schema removed index \"~s\" but no DROP INDEX migration", [Name]);
describe_op({execute, SQL}) ->
    io_lib:format("missing execute: ~s", [SQL]).

unique_word(true) -> "UNIQUE ";
unique_word(_) -> "".

format_cols(Cols) ->
    Names = [atom_to_list(C) || C <- Cols],
    string:join(Names, ", ").
