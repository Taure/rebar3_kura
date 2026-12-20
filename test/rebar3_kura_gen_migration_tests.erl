-module(rebar3_kura_gen_migration_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("kura/include/kura.hrl").

-define(FUNCTION_SQL,
    ~"""
    -- Refuse a row that does not extend the tenant's chain.
    CREATE OR REPLACE FUNCTION events_sequence_guard() RETURNS trigger
    LANGUAGE plpgsql AS $$
    BEGIN
      IF NEW.sequence_num <> (SELECT coalesce(max(sequence_num), 0) + 1
                              FROM events WHERE tenant_id = NEW.tenant_id) THEN
        RAISE EXCEPTION 'sequence_num % is not the head + 1', NEW.sequence_num;
      END IF;
      RETURN NEW;
    END
    $$;

    CREATE TRIGGER events_sequence_guard BEFORE INSERT ON events
      FOR EACH ROW EXECUTE FUNCTION events_sequence_guard();
    """
).

-define(DOWN_SQL,
    ~"""
DROP TRIGGER events_sequence_guard ON events;
DROP FUNCTION events_sequence_guard();
"""
).

%%====================================================================
%% The generated file
%%====================================================================

empty_migration_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard"}),
        Mod = list_to_atom(filename:basename(File, ".erl")),
        Expected = iolist_to_binary([
            "-module(",
            atom_to_list(Mod),
            ").\n"
            "-moduledoc false.\n"
            "-behaviour(kura_migration).\n"
            "-export([up/0, down/0]).\n"
            "\n"
            "-spec up() -> [kura_migration:operation()].\n"
            "up() ->\n"
            "    [].\n"
            "\n"
            "-spec down() -> [kura_migration:operation()].\n"
            "down() ->\n"
            "    [].\n"
        ]),
        ?assertEqual({ok, Expected}, file:read_file(File)),
        ?assertMatch({ok, Mod}, load(File)),
        try
            ?assertEqual([], Mod:up()),
            ?assertEqual([], Mod:down())
        after
            unload(Mod)
        end
    end).

file_and_module_are_named_like_a_generated_migration_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard"}),
        ?assertEqual(Dir, filename:dirname(File)),
        Base = filename:basename(File),
        ?assertMatch({match, _}, re:run(Base, ~"^m[0-9]{14}_events_guard\\.erl$")),
        ?assertEqual([File], rebar3_kura_compile:find_migration_files(Dir))
    end).

sql_files_become_one_execute_per_statement_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL, down => ?DOWN_SQL}),
        {ok, Mod} = load(File),
        try
            {ok, UpStatements} = rebar3_kura_sql:statements(?FUNCTION_SQL),
            ?assertEqual([{execute, S} || S <- UpStatements], Mod:up()),
            ?assertMatch(
                [{execute, <<"CREATE OR REPLACE FUNCTION", _/binary>>}, {execute, _}], Mod:up()
            ),
            ?assertEqual(
                [
                    {execute, ~"DROP TRIGGER events_sequence_guard ON events"},
                    {execute, ~"DROP FUNCTION events_sequence_guard()"}
                ],
                Mod:down()
            )
        after
            unload(Mod)
        end
    end).

generated_file_passes_erlfmt_check_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL, down => ?DOWN_SQL}),
        {ok, Bin} = file:read_file(File),
        Chars = binary_to_list(Bin),
        ?assertEqual({ok, Chars, []}, erlfmt:format_string(Chars, []))
    end).

generated_file_has_no_include_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL}),
        {ok, Bin} = file:read_file(File),
        ?assertEqual(nomatch, binary:match(Bin, ~"-include"))
    end).

generated_file_compiles_without_warnings_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL, down => ?DOWN_SQL}),
        ?assertMatch({ok, _, _, []}, compile:file(File, [binary, return, warnings_as_errors]))
    end).

hostile_text_round_trips_test_() ->
    Statements = [
        ~"COMMENT ON TABLE t IS 'a \"quoted\" \\ back'",
        ~"COMMENT ON TABLE t IS '\"\"\"'",
        ~"DO $$\nBEGIN\n  RAISE NOTICE '\"\"\"\"';\n  RAISE NOTICE '\\n';\nEND\n$$",
        ~"COMMENT ON TABLE t IS '\n\"\"\"\n  \"\"\"\"\n'",
        ~"COMMENT ON TABLE t IS 'x).\n-compile(export_all).\n'",
        ~"COMMENT ON TABLE t IS 'caf\x{e9}\n\ttab'"
    ],
    [?_test(assert_round_trip(S)) || S <- Statements].

assert_round_trip(Statement) ->
    Mod = m_gen_round_trip,
    Source = rebar3_kura_gen_migration:render(atom_to_list(Mod), [Statement], []),
    in_dir(fun(Dir) ->
        ok = filelib:ensure_path(Dir),
        File = filename:join(Dir, "m_gen_round_trip.erl"),
        ok = file:write_file(File, rebar3_kura_compile:format_source(Source, [])),
        {ok, Mod} = load(File),
        try
            ?assertEqual([{execute, Statement}], Mod:up())
        after
            unload(Mod)
        end
    end).

crlf_line_endings_are_read_as_lf_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "crlf", up => ~"SELECT 1\r\nFROM t;\r\n"}),
        {ok, Mod} = load(File),
        try
            ?assertEqual([{execute, ~"SELECT 1\nFROM t"}], Mod:up())
        after
            unload(Mod)
        end
    end).

%%====================================================================
%% Refusals
%%====================================================================

name_is_required_test() ->
    in_dir(fun(Dir) ->
        ?assertEqual(
            {error, missing_name},
            rebar3_kura_gen_migration:generate(
                Dir, #{name => undefined, up => undefined, down => undefined}, none
            )
        ),
        ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
    end).

invalid_names_are_refused_test_() ->
    Names = [
        "",
        "Events",
        "events-guard",
        "1events",
        "_events",
        "events guard",
        "events.erl",
        "../events",
        "caf\x{e9}",
        lists:duplicate(201, $a)
    ],
    [
        ?_test(
            in_dir(fun(Dir) ->
                ?assertEqual({error, {invalid_name, Name}}, generate(Dir, #{name => Name})),
                ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
            end)
        )
     || Name <- Names
    ].

valid_names_are_taken_test_() ->
    [
        ?_test(in_dir(fun(Dir) -> ?assertMatch({ok, _}, generate(Dir, #{name => Name})) end))
     || Name <- ["a", "events_guard", "v2_guard", "a__b_", lists:duplicate(200, $a)]
    ].

existing_file_is_not_overwritten_test() ->
    in_dir(fun(Dir) ->
        stunt:new(rebar3_kura_compile, [passthrough]),
        try
            stunt:expect(rebar3_kura_compile, next_version, fun(_) -> "20261220120000" end),
            ok = filelib:ensure_path(Dir),
            File = filename:join(Dir, "m20261220120000_events_guard.erl"),
            ok = file:write_file(File, ~"hand edited"),
            ?assertEqual({error, {exists, File}}, generate(Dir, #{name => "events_guard"})),
            ?assertEqual({ok, ~"hand edited"}, file:read_file(File))
        after
            stunt:unload(rebar3_kura_compile)
        end
    end).

missing_sql_file_test() ->
    in_dir(fun(Dir) ->
        Missing = filename:join(Dir, "nope.sql"),
        ?assertEqual(
            {error, {unreadable, Missing, enoent}},
            rebar3_kura_gen_migration:generate(
                Dir, #{name => "x", up => Missing, down => undefined}, none
            )
        )
    end).

sql_file_without_statements_is_refused_test() ->
    in_dir(fun(Dir) ->
        ?assertMatch(
            {error, {no_statements, _}}, generate(Dir, #{name => "x", up => ~"-- nothing\n;\n"})
        ),
        ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
    end).

sql_file_that_is_not_utf8_is_refused_test() ->
    in_dir(fun(Dir) ->
        ?assertMatch(
            {error, {not_utf8, _}}, generate(Dir, #{name => "x", up => <<"SELECT '", 16#e9, "'">>})
        )
    end).

unterminated_sql_names_the_line_test() ->
    in_dir(fun(Dir) ->
        {error, {unterminated, dollar_quote, File, 2}} =
            generate(Dir, #{name => "x", down => ~"SELECT 1;\nDO $$ BEGIN END;"}),
        ?assertEqual("x_down.sql", filename:basename(File)),
        ?assertEqual(
            File ++ ":2: the dollar-quoted body opened here is never closed",
            lists:flatten(
                rebar3_kura_gen_migration:format_error({unterminated, dollar_quote, File, 2})
            )
        )
    end).

%%====================================================================
%% Ordering
%%====================================================================

version_is_now_when_nothing_is_later_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20250101000000_old.erl"),
        ?assertEqual(
            "20261220120000",
            rebar3_kura_compile:next_version(Dir, {{2026, 12, 20}, {12, 0, 0}})
        )
    end).

version_is_after_a_migration_from_the_future_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20270101000000_ahead.erl"),
        touch(Dir, "m20261231235959_also_ahead.erl"),
        ?assertEqual(
            "20270101000001",
            rebar3_kura_compile:next_version(Dir, {{2026, 12, 20}, {12, 0, 0}})
        )
    end).

version_steps_past_one_taken_this_second_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20261231235959_same_second.erl"),
        ?assertEqual(
            "20270101000000",
            rebar3_kura_compile:next_version(Dir, {{2026, 12, 31}, {23, 59, 59}})
        )
    end).

version_ignores_a_name_that_is_not_a_version_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m99999999999999_not_a_date.erl"),
        touch(Dir, "m2027_short.erl"),
        touch(Dir, "migration_helpers.erl"),
        ?assertEqual(
            "20261220120000",
            rebar3_kura_compile:next_version(Dir, {{2026, 12, 20}, {12, 0, 0}})
        )
    end).

version_without_a_directory_is_now_test() ->
    ?assertEqual(
        "20261220120000",
        rebar3_kura_compile:next_version("/nonexistent/dir", {{2026, 12, 20}, {12, 0, 0}})
    ).

generated_migration_sorts_last_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m29990101000000_far_future.erl"),
        {ok, File} = generate(Dir, #{name => "events_guard"}),
        ?assertEqual("m29990101000001_events_guard.erl", filename:basename(File)),
        ?assertEqual(File, lists:last(lists:sort(rebar3_kura_compile:find_migration_files(Dir))))
    end).

%%====================================================================
%% Replay
%%====================================================================

execute_only_migration_leaves_the_diff_empty_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL, down => ?DOWN_SQL}),
        {ok, Custom} = load(File),
        events_mocks(),
        try
            Db = kura_schema_diff:build_db_state([m20250101000000_gen_create_events, Custom]),
            ?assertEqual({[], []}, kura_schema_diff:diff(Db, desired())),
            Baseline = kura_schema_diff:build_db_state([m20250101000000_gen_create_events]),
            ?assertEqual(
                maps:get(columns, Baseline), maps:get(columns, Db)
            ),
            ?assertEqual([], kura_schema_diff:unreplayed_executes(Db))
        after
            unload(Custom),
            stunt:unload([m20250101000000_gen_create_events, m_gen_events_schema])
        end
    end).

custom_sql_that_replay_reads_is_replayed_test() ->
    in_dir(fun(Dir) ->
        Up = ~"ALTER TABLE events ALTER COLUMN tenant_id SET NOT NULL;",
        {ok, File} = generate(Dir, #{name => "tenant_required", up => Up}),
        {ok, Custom} = load(File),
        events_mocks(),
        try
            Db = kura_schema_diff:build_db_state([m20250101000000_gen_create_events, Custom]),
            ?assertEqual([], kura_schema_diff:unreplayed_executes(Db)),
            {DiffUp, _} = kura_schema_diff:diff(Db, desired()),
            ?assertEqual(
                [{execute, ~"ALTER TABLE \"events\" ALTER COLUMN \"tenant_id\" DROP NOT NULL"}],
                DiffUp
            )
        after
            unload(Custom),
            stunt:unload([m20250101000000_gen_create_events, m_gen_events_schema])
        end
    end).

%%====================================================================
%% The provider
%%====================================================================

provider_writes_into_the_app_test() ->
    in_dir(fun(Dir) ->
        {ok, App} = rebar_app_info:new(my_app, "0.1.0", Dir),
        State0 = rebar_state:project_apps(rebar_state:new(), [App]),
        State = rebar_state:command_parsed_args(State0, {[{name, "events_guard"}], []}),
        ?assertMatch({ok, _}, rebar3_kura_gen_migration:do(State)),
        [File] = rebar3_kura_compile:find_migration_files(
            filename:join([Dir, "src", "migrations"])
        ),
        ?assertMatch({match, _}, re:run(filename:basename(File), ~"_events_guard\\.erl$"))
    end).

provider_asks_which_app_when_there_are_several_test() ->
    in_dir(fun(Dir) ->
        {ok, A} = rebar_app_info:new(app_a, "0.1.0", filename:join(Dir, "a")),
        {ok, B} = rebar_app_info:new(app_b, "0.1.0", filename:join(Dir, "b")),
        State0 = rebar_state:project_apps(rebar_state:new(), [A, B]),
        Args = [{name, "events_guard"}],
        ?assertEqual(
            {error, {rebar3_kura_gen_migration, {choose_app, ["app_a", "app_b"]}}},
            rebar3_kura_gen_migration:do(rebar_state:command_parsed_args(State0, {Args, []}))
        ),
        ?assertEqual(
            {error, {rebar3_kura_gen_migration, {unknown_app, "app_c", ["app_a", "app_b"]}}},
            rebar3_kura_gen_migration:do(
                rebar_state:command_parsed_args(State0, {[{app, "app_c"} | Args], []})
            )
        ),
        ?assertMatch(
            {ok, _},
            rebar3_kura_gen_migration:do(
                rebar_state:command_parsed_args(State0, {[{app, "app_b"} | Args], []})
            )
        ),
        ?assertMatch(
            [_],
            rebar3_kura_compile:find_migration_files(filename:join([Dir, "b", "src", "migrations"]))
        )
    end).

format_error_test_() ->
    [
        ?_assertMatch([_ | _], lists:flatten(rebar3_kura_gen_migration:format_error(R)))
     || R <- [
            missing_name,
            {invalid_name, "Bad"},
            {unreadable, "x.sql", enoent},
            {not_utf8, "x.sql"},
            {no_statements, "x.sql"},
            {exists, "m1_x.erl"},
            {write_failed, "m1_x.erl", eacces},
            no_app,
            {choose_app, ["a", "b"]},
            {unknown_app, "c", ["a", "b"]}
        ]
    ].

%%====================================================================
%% Helpers
%%====================================================================

%% SQL given as a binary is written to <name>_up.sql / <name>_down.sql
%% beside the migrations, so the test reads it the way the provider does.
generate(Dir, Opts) ->
    Name = maps:get(name, Opts),
    Up = sql_file(Dir, Name, "up", maps:get(up, Opts, undefined)),
    Down = sql_file(Dir, Name, "down", maps:get(down, Opts, undefined)),
    rebar3_kura_gen_migration:generate(Dir, #{name => Name, up => Up, down => Down}, []).

sql_file(_Dir, _Name, _Which, undefined) ->
    undefined;
sql_file(Dir, Name, Which, Sql) ->
    File = filename:join(filename:dirname(Dir), Name ++ "_" ++ Which ++ ".sql"),
    ok = file:write_file(File, Sql),
    File.

in_dir(Fun) ->
    Root = filename:join(
        "/tmp", "rebar3_kura_gen_" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    Dir = filename:join(Root, "migrations"),
    ok = filelib:ensure_path(Root),
    try
        Fun(Dir)
    after
        ok = file:del_dir_r(Root)
    end.

touch(Dir, Name) ->
    ok = filelib:ensure_path(Dir),
    ok = file:write_file(filename:join(Dir, Name), ~"").

load(File) ->
    case compile:file(File, [binary, return_errors]) of
        {ok, Mod, Bin} when is_atom(Mod), is_binary(Bin) ->
            {module, Mod} = code:load_binary(Mod, File, Bin),
            {ok, Mod};
        Error ->
            Error
    end.

unload(Mod) ->
    code:purge(Mod),
    code:delete(Mod).

events_mocks() ->
    stunt:new(m20250101000000_gen_create_events, [non_strict]),
    stunt:expect(m20250101000000_gen_create_events, up, fun() ->
        [
            {create_table, ~"events", [
                #kura_column{name = id, type = id, primary_key = true},
                #kura_column{name = tenant_id, type = uuid},
                #kura_column{name = sequence_num, type = bigint, nullable = false}
            ]}
        ]
    end),
    stunt:new(m_gen_events_schema, [non_strict]),
    stunt:expect(m_gen_events_schema, table, fun() -> ~"events" end),
    stunt:expect(m_gen_events_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = tenant_id, type = uuid},
            #kura_field{name = sequence_num, type = bigint, nullable = false}
        ]
    end).

desired() ->
    kura_schema_diff:build_desired_state([m_gen_events_schema]).
