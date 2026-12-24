-module(rebar3_kura_compile).
-moduledoc """
`rebar3 kura compile`, which runs as a pre-compile hook: diffs the
`kura_schema` modules against the migration history and writes a migration
to `src/migrations/` when they differ. The other commands share its helpers.
""".

-export([init/1, do/1, format_error/1]).
-export([
    ensure_kura_on_path/1,
    ensure_code_path/1,
    find_schema_files/2,
    find_migration_files/1,
    compile_opts/1,
    compile_all/3,
    cleanup/1,
    render_migration/4,
    report_unreplayed/1,
    report_embedded/1,
    erlfmt_opts/1,
    format_source/2,
    next_version/1
]).

-ifdef(TEST).
-export([derive_description/1, next_version/2, generate_migration/5]).
-endif.

-include_lib("kura/include/kura.hrl").

-export_type([fmt_opt/0]).

-doc "An erlfmt option taken from the project's `{erlfmt, [...]}` config: `print_width` or the pragma setting.".
-type fmt_opt() :: {print_width, pos_integer()} | {pragma, require | insert | delete}.

-define(PROVIDER, compile).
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
        {example, "rebar3 kura compile"},
        {opts, []},
        {short_desc, "Auto-generate Kura migrations from schema changes"},
        {desc,
            "Diffs kura_schema modules against existing migrations and generates new migration files."}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc false.
do(State) ->
    Apps =
        case rebar_state:current_app(State) of
            undefined -> rebar_state:project_apps(State);
            AppInfo -> [AppInfo]
        end,
    FmtOpts = erlfmt_opts(State),
    ensure_code_path(State),
    lists:foreach(fun(AppInfo) -> process_app(AppInfo, FmtOpts) end, Apps),
    {ok, State}.

-doc false.
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%%====================================================================
%% Internal
%%====================================================================

%% An association can point at a schema module that lives in a dependency -
%% that is the whole shape of an extension, whose schemas ship in a dep of
%% the host. Resolving its target table means loading that module, which
%% means every dep's and sibling app's ebin has to be on the code path
%% before the diff runs.
-doc false.
ensure_code_path(State) ->
    Apps = rebar_state:all_deps(State) ++ rebar_state:project_apps(State),
    lists:foreach(fun(App) -> add_ebin(rebar_app_info:ebin_dir(App)) end, Apps),
    ensure_kura_on_path(State).

add_ebin(Dir) ->
    case filelib:is_dir(Dir) of
        true ->
            _ = code:add_pathz(Dir),
            ok;
        false ->
            ok
    end.

-doc false.
ensure_kura_on_path(State) ->
    case code:lib_dir(kura) of
        {error, bad_name} ->
            AllDeps = rebar_state:all_deps(State),
            case [D || D <- AllDeps, rebar_app_info:name(D) =:= <<"kura">>] of
                [KuraDep] ->
                    Dir = rebar_app_info:dir(KuraDep),
                    code:add_pathz(filename:join(Dir, "ebin")),
                    ok;
                [] ->
                    rebar_api:abort("kura dependency not found", [])
            end;
        _ ->
            ok
    end.

process_app(AppInfo, FmtOpts) ->
    AppDir = rebar_app_info:dir(AppInfo),
    SrcDir = filename:join(AppDir, "src"),
    MigDir = filename:join(SrcDir, "migrations"),

    SchemaFiles = find_schema_files(SrcDir, MigDir),
    MigFiles = find_migration_files(MigDir),

    CompileOpts = compile_opts(AppInfo),
    {SchemaMods, MigMods} = compile_all(SchemaFiles, MigFiles, CompileOpts),
    AllLoaded = SchemaMods ++ MigMods,

    try
        DbState = kura_schema_diff:build_db_state(MigMods),
        report_unreplayed(kura_schema_diff:unreplayed_executes(DbState)),
        DesiredState = kura_schema_diff:build_desired_state(SchemaMods),
        report_embedded(kura_schema_diff:embedded_schemas(DesiredState)),
        report_unsupported(kura_schema_diff:unsupported_schemas(DesiredState)),
        case kura_schema_diff:diff(DbState, DesiredState) of
            {[], []} ->
                rebar_api:info("kura: schemas up to date", []);
            {UpOps, DownOps} ->
                filelib:ensure_dir(filename:join(MigDir, ".")),
                Extensions = kura_schema_diff:required_extensions(DbState, UpOps),
                generate_migration(MigDir, UpOps, DownOps, Extensions, FmtOpts),
                rebar_api:info("kura: migration generated", [])
        end
    catch
        error:{kura_schema_diff, Reason} ->
            rebar_api:abort("kura: ~ts", [kura_schema_diff:format_error(Reason)])
    after
        cleanup(AllLoaded)
    end.

%% Skipped rather than fatal, and said out loud on every run: the table is
%% hand-managed from here on, but every other table still generates.
report_unsupported([]) ->
    ok;
report_unsupported([{_Mod, Reason} | Rest]) ->
    rebar_api:warn(
        "kura: no migration generated - ~ts", [kura_schema_diff:format_error(Reason)]
    ),
    report_unsupported(Rest).

%% Replay cannot see what these did, so any drift on the tables they name
%% may be false. Said on every run for the same reason as above.
-doc false.
-spec report_unreplayed([binary()]) -> ok.
report_unreplayed(Statements) ->
    _ = [
        rebar_api:warn(
            "kura: migration history has a statement replay cannot read, so drift "
            "reported on the table it names may be false: ~ts",
            [SQL]
        )
     || SQL <- Statements
    ],
    ok.

%% kura's guides once told embedded schemas to declare the behaviour, and
%% such a module is still found by find_schema_files/2.
-doc false.
-spec report_embedded([kura_schema_diff:embedded()]) -> ok.
report_embedded(Embedded) ->
    _ = [report_embedded_one(E) || E <- Embedded],
    ok.

report_embedded_one({Mod, Parent, skipped}) ->
    rebar_api:warn(
        "kura: ~s is embedded by ~s, so no table is generated for it. "
        "An embedded schema should not declare -behaviour(kura_schema)",
        [Mod, Parent]
    );
report_embedded_one({Mod, Parent, {table, Table}}) ->
    rebar_api:warn(
        "kura: ~s is embedded by ~s and also declares table \"~ts\", which is "
        "still generated. If it is only an embed, remove -behaviour(kura_schema)",
        [Mod, Parent, Table]
    ).

-doc false.
find_schema_files(SrcDir, MigDir) ->
    AllErl = filelib:wildcard(filename:join([SrcDir, "**", "*.erl"])),
    [
        F
     || F <- AllErl,
        not lists:prefix(MigDir, F),
        is_schema_file(F)
    ].

is_schema_file(File) ->
    {ok, Bin} = file:read_file(File),
    re:run(Bin, "-behaviou?r\\(kura_schema\\)") =/= nomatch.

-doc false.
find_migration_files(MigDir) ->
    case filelib:is_dir(MigDir) of
        true ->
            filelib:wildcard(filename:join(MigDir, "m*.erl"));
        false ->
            []
    end.

-doc false.
compile_opts(AppInfo) ->
    AppDir = rebar_app_info:dir(AppInfo),
    [
        binary,
        return_errors,
        {i, filename:join(AppDir, "include")},
        {i, filename:join(AppDir, "src")}
    ].

-doc false.
compile_all(SchemaFiles, MigFiles, Opts) ->
    SchemaMods = [compile_and_load(F, Opts) || F <- SchemaFiles],
    MigMods = [compile_and_load(F, Opts) || F <- lists:sort(MigFiles)],
    {SchemaMods, MigMods}.

compile_and_load(File, Opts) ->
    case compile:file(File, Opts) of
        {ok, Mod, Bin} when is_atom(Mod), is_binary(Bin) ->
            {module, Mod} = code:load_binary(Mod, File, Bin),
            Mod;
        {ok, Mod, Bin, _Warnings} when is_atom(Mod), is_binary(Bin) ->
            {module, Mod} = code:load_binary(Mod, File, Bin),
            Mod;
        {error, Errors, _Warnings} ->
            rebar_api:abort("Failed to compile ~s: ~p", [File, Errors])
    end.

-doc false.
cleanup(Modules) ->
    lists:foreach(
        fun(Mod) ->
            code:purge(Mod),
            code:delete(Mod)
        end,
        Modules
    ).

%%====================================================================
%% Migration generation
%%====================================================================

generate_migration(MigDir, UpOps, DownOps, Extensions, FmtOpts) ->
    Timestamp = next_version(MigDir),
    Desc = derive_description(UpOps),
    ModName = lists:flatten(io_lib:format("m~s_~s", [Timestamp, Desc])),
    FileName = filename:join(MigDir, ModName ++ ".erl"),

    Content = format_source(render_migration(ModName, UpOps, DownOps, Extensions), FmtOpts),
    ok = file:write_file(FileName, Content),
    rebar_api:info("kura: generated ~s", [FileName]).

-doc false.
-spec next_version(file:filename()) -> string().
next_version(MigDir) ->
    next_version(MigDir, calendar:universal_time()).

%% kura_migrator orders migrations by the integer their 14 digits spell, date
%% or not, so that is the order a new one has to come last in.
-spec next_version(file:filename(), calendar:datetime()) -> string().
next_version(MigDir, Now) ->
    Current = version_integer(Now),
    Versions = [V || F <- find_migration_files(MigDir), V <- file_version(F)],
    Next =
        case lists:max([0 | Versions]) of
            Latest when Latest < Current -> Current;
            Latest -> successor(Latest)
        end,
    lists:flatten(io_lib:format("~14..0B", [Next])).

-spec file_version(file:filename()) -> [non_neg_integer()].
file_version(File) ->
    case re:run(filename:basename(File), ~"^m([0-9]{14})_", [{capture, all_but_first, list}]) of
        {match, [Digits]} -> [list_to_integer(Digits)];
        nomatch -> []
    end.

-spec successor(non_neg_integer()) -> non_neg_integer().
successor(Version) ->
    Y = Version div 10000000000,
    [Mo, D, H, Mi, S] = [Version div Unit rem 100 || Unit <- [100000000, 1000000, 10000, 100, 1]],
    case calendar:valid_date(Y, Mo, D) andalso H < 24 andalso Mi < 60 andalso S < 60 of
        true ->
            Secs = calendar:datetime_to_gregorian_seconds({{Y, Mo, D}, {H, Mi, S}}) + 1,
            version_integer(calendar:gregorian_seconds_to_datetime(Secs));
        false ->
            Version + 1
    end.

-spec version_integer(calendar:datetime()) -> non_neg_integer().
version_integer({{Y, Mo, D}, {H, Mi, S}}) ->
    ((((Y * 100 + Mo) * 100 + D) * 100 + H) * 100 + Mi) * 100 + S.

derive_description(Ops) ->
    case described(Ops) of
        {Verb, Table} ->
            case rebar3_kura_introspect_pg:valid_ident(Table) of
                true -> Verb ++ binary_to_list(Table);
                false -> "update_schema"
            end;
        none ->
            "update_schema"
    end.

%% The description becomes part of the module name and the file name of the
%% migration, so a table is only named in it when it is a plain identifier.
-spec described([kura_schema_diff:operation()]) -> {string(), binary()} | none.
described([{create_table, Table, _} | Rest]) ->
    created(Table, Rest);
described([{create_table, Table, _, _} | Rest]) ->
    created(Table, Rest);
described([{alter_table, Table, _} | Rest]) ->
    case lists:all(fun(Op) -> is_index_op(Op) orelse is_execute_op(Op) end, Rest) of
        true -> {"alter_", Table};
        false -> none
    end;
described([{drop_table, Table}]) ->
    {"drop_", Table};
described(_Ops) ->
    none.

-spec created(binary(), [kura_schema_diff:operation()]) -> {string(), binary()} | none.
created(Table, Rest) ->
    case lists:all(fun is_index_op/1, Rest) of
        true -> {"create_", Table};
        false -> none
    end.

is_index_op({create_index, _, _, _}) -> true;
is_index_op({create_index, _, _, _, _}) -> true;
is_index_op({drop_index, _}) -> true;
is_index_op(_) -> false.

is_execute_op({execute, _}) -> true;
is_execute_op(_) -> false.

%% erlfmt is not a dependency of this plugin. A project that formats with it
%% lists it in project_plugins (or plugins), and that copy, with the
%% project's own print width and pragma setting, is the one
%% `rebar3 fmt --check` holds generated files to. An erlfmt that is only a
%% dependency is not the project's formatter and is not used, even though it
%% is on the code path. rebar3 does not always load a plugin's modules up
%% front, so being configured is the test, not being loaded. Without it the
%% source is written as rendered.
-doc false.
-spec erlfmt_opts(term()) -> none | [fmt_opt()].
erlfmt_opts(State) ->
    case erlfmt_plugin(State) andalso code:ensure_loaded(erlfmt) =:= {module, erlfmt} of
        true -> erlfmt_config(rebar_state:get(State, erlfmt, []));
        false -> none
    end.

erlfmt_plugin(State) ->
    Plugins = rebar_state:get(State, project_plugins, []) ++ rebar_state:get(State, plugins, []),
    lists:any(fun(P) -> plugin_name(P) =:= erlfmt end, Plugins).

plugin_name(Name) when is_atom(Name) -> Name;
plugin_name(Plugin) when is_tuple(Plugin), tuple_size(Plugin) >= 1 -> element(1, Plugin);
plugin_name(_) -> undefined.

-spec erlfmt_config(term()) -> [fmt_opt()].
erlfmt_config(Config) when is_list(Config) ->
    Width = [{print_width, W} || {print_width, W} <- Config, is_integer(W), W > 0],
    Pragma = [{pragma, Mode} || P <- Config, Mode <- pragma(P)],
    lists:sublist(Width, 1) ++ lists:sublist(Pragma, 1);
erlfmt_config(_) ->
    [].

-spec pragma(term()) -> [require | insert | delete].
pragma(require_pragma) -> [require];
pragma(insert_pragma) -> [insert];
pragma(delete_pragma) -> [delete];
pragma(_) -> [].

-doc false.
-spec format_source(iodata(), none | [fmt_opt()]) -> binary().
format_source(Source, none) ->
    iolist_to_binary(Source);
format_source(Source, Opts) ->
    Bin = iolist_to_binary(Source),
    case unicode:characters_to_list(Bin) of
        Chars when is_list(Chars) ->
            case erlfmt:format_string(Chars, Opts) of
                {ok, Formatted, _Warnings} -> utf8_or(Formatted, Bin);
                _ -> Bin
            end;
        _ ->
            Bin
    end.

-spec utf8_or(string(), binary()) -> binary().
utf8_or(Chars, Fallback) ->
    case unicode:characters_to_binary(Chars) of
        Out when is_binary(Out) -> Out;
        _ -> Fallback
    end.

-doc false.
render_migration(ModName, UpOps, DownOps, Extensions) ->
    io_lib:format(
        "-module(~s).~n"
        "-moduledoc false.~n"
        "-behaviour(kura_migration).~n"
        "-include_lib(\"kura/include/kura.hrl\").~n"
        "-export([up/0, down/0]).~n"
        "~n"
        "-spec up() -> [kura_migration:operation()].~n"
        "up() ->~n"
        "    ~s.~n"
        "~n"
        "-spec down() -> [kura_migration:operation()].~n"
        "down() ->~n"
        "    ~s.~n",
        [ModName, render_up_ops(UpOps, Extensions), render_ops(DownOps)]
    ).

render_up_ops(Ops, []) ->
    render_ops(Ops);
render_up_ops(Ops, Extensions) ->
    [
        "[\n"
        "     %% On PostgreSQL these column types need an extension. Uncomment\n"
        "     %% unless it is missing and this role cannot create it; where it\n"
        "     %% exists this is a no-op for any role.\n",
        [extension_hint(E) || E <- Extensions],
        "     ",
        op_list(Ops),
        "]"
    ].

%% Written into a comment, where a newline would end it.
extension_hint(Name) ->
    case re:run(Name, ~"\\A[a-z_][a-z0-9_]*\\z", [{capture, none}]) of
        match ->
            [
                "     %% {execute, ",
                sigil(<<"CREATE EXTENSION IF NOT EXISTS ", Name/binary>>),
                "},\n"
            ];
        nomatch ->
            error({invalid_extension_name, Name})
    end.

render_ops(Ops) ->
    ["[", op_list(Ops), "]"].

op_list(Ops) ->
    lists:join(",\n     ", [render_op(Op) || Op <- Ops]).

render_op({create_table, Table, Cols}) ->
    ColStrs = lists:join(",\n        ", [render_column(C) || C <- Cols]),
    io_lib:format("{create_table, ~s, [~n        ~s~n    ]}", [sigil(Table), ColStrs]);
render_op({create_table, Table, Cols, Constraints}) ->
    ColStrs = lists:join(",\n        ", [render_column(C) || C <- Cols]),
    io_lib:format(
        "{create_table, ~s, [~n        ~s~n    ], ~s}",
        [sigil(Table), ColStrs, render_constraints(Constraints)]
    );
render_op({drop_table, Table}) ->
    io_lib:format("{drop_table, ~s}", [sigil(Table)]);
render_op({alter_table, Table, AlterOps}) ->
    OpStrs = lists:join(",\n        ", [render_alter_op(Op) || Op <- AlterOps]),
    io_lib:format("{alter_table, ~s, [~n        ~s~n    ]}", [sigil(Table), OpStrs]);
render_op({create_index, Table, Columns, Opts}) ->
    io_lib:format("{create_index, ~s, ~s, ~w}", [sigil(Table), names(Columns), Opts]);
render_op({create_index, Name, Table, Columns, Opts}) ->
    io_lib:format(
        "{create_index, ~s, ~s, ~s, ~w}", [sigil(Name), sigil(Table), names(Columns), Opts]
    );
render_op({drop_index, Name}) ->
    io_lib:format("{drop_index, ~s}", [sigil(Name)]);
render_op({execute, SQL}) ->
    io_lib:format("{execute, ~s}", [sigil(SQL)]).

%% Names and SQL come from schemas and from migration history, so they are
%% escaped into the sigil: `~"..."` interprets backslash escapes, and an
%% unescaped quote would end the literal and let the rest run as code.
sigil(Bin) ->
    Escaped = binary:replace(Bin, [<<$\\>>, <<$">>], <<$\\>>, [global, {insert_replaced, 1}]),
    [$~, $", Escaped, $"].

-spec render_constraints([kura_schema_diff:constraint()]) -> iolist().
render_constraints(Constraints) ->
    ["[", lists:join(", ", [render_constraint(C) || C <- Constraints]), "]"].

-spec render_constraint(kura_schema_diff:constraint()) -> iolist().
render_constraint({check, Expr}) ->
    ["{check, ", sigil(Expr), "}"];
render_constraint({Kind, Cols}) ->
    io_lib:format("{~p, ~s}", [Kind, names(Cols)]).

render_alter_op({add_column, Col}) ->
    io_lib:format("{add_column, ~s}", [render_column(Col)]);
render_alter_op({drop_column, Name}) ->
    io_lib:format("{drop_column, ~s}", [name(Name)]);
render_alter_op({modify_column, Name, Type}) ->
    io_lib:format("{modify_column, ~s, ~p}", [name(Name), Type]);
render_alter_op({rename_column, Old, New}) ->
    io_lib:format("{rename_column, ~s, ~s}", [name(Old), name(New)]).

%% A column named by a binary is written as the atom of that text, always
%% quoted, so a migration reads the same whatever the name holds. The atom
%% is made when the migration is loaded, not here.
-spec name(term()) -> iodata().
name(Name) when is_binary(Name) ->
    case unicode:characters_to_list(Name) of
        Chars when is_list(Chars) -> utf8(io_lib:write_string(Chars, $'));
        _NotUtf8 -> utf8(io_lib:write_string(binary_to_list(Name), $'))
    end;
name(Name) when is_atom(Name) ->
    utf8(io_lib:write_atom(Name));
name(Name) ->
    io_lib:format("~p", [Name]).

%% The source is written as UTF-8, and a character list holds code points.
-spec utf8(io_lib:chars()) -> binary().
utf8(Chars) ->
    case unicode:characters_to_binary(Chars) of
        Written when is_binary(Written) -> Written;
        _ -> error({kura, {unwritable_name, Chars}})
    end.

-spec names(term()) -> iodata().
names(Names) when is_list(Names) ->
    ["[", lists:join(",", [name(Name) || Name <- Names]), "]"];
names(NotAList) ->
    io_lib:format("~p", [NotAList]).

render_column(#kura_column{
    name = N,
    type = T,
    nullable = Null,
    default = Def,
    primary_key = PK,
    references = Refs,
    on_delete = OnDel,
    on_update = OnUpd
}) ->
    Parts = [io_lib:format("name = ~s", [name(N)]), io_lib:format("type = ~p", [T])],
    Parts2 =
        case PK of
            true -> Parts ++ ["primary_key = true"];
            false -> Parts
        end,
    Parts3 =
        case Null of
            false -> Parts2 ++ ["nullable = false"];
            true -> Parts2
        end,
    Parts4 =
        case Def of
            undefined -> Parts3;
            _ -> Parts3 ++ [io_lib:format("default = ~p", [Def])]
        end,
    Parts5 =
        case Refs of
            undefined ->
                Parts4;
            {RefTable, RefCol} ->
                Parts4 ++ [io_lib:format("references = {~s, ~s}", [sigil(RefTable), name(RefCol)])];
            _ ->
                Parts4 ++ [io_lib:format("references = ~p", [Refs])]
        end,
    Parts6 =
        case OnDel of
            undefined -> Parts5;
            _ -> Parts5 ++ [io_lib:format("on_delete = ~p", [OnDel])]
        end,
    Parts7 =
        case OnUpd of
            undefined -> Parts6;
            _ -> Parts6 ++ [io_lib:format("on_update = ~p", [OnUpd])]
        end,
    io_lib:format("#kura_column{~s}", [lists:join(", ", Parts7)]).
