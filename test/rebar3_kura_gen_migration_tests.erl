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

named_like_generated_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard"}),
        ?assertEqual(Dir, filename:dirname(File)),
        Base = filename:basename(File),
        ?assertMatch({match, _}, re:run(Base, ~"^m[0-9]{14}_events_guard\\.erl$")),
        ?assertEqual([File], rebar3_kura_compile:find_migration_files(Dir))
    end).

execute_per_statement_test() ->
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

passes_erlfmt_check_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL, down => ?DOWN_SQL}),
        {ok, Bin} = file:read_file(File),
        Chars = binary_to_list(Bin),
        ?assertEqual({ok, Chars, []}, erlfmt:format_string(Chars, []))
    end).

has_no_include_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{name => "events_guard", up => ?FUNCTION_SQL, down => ?DOWN_SQL}),
        {ok, Bin} = file:read_file(File),
        ?assertEqual(nomatch, binary:match(Bin, ~"-include"))
    end).

compiles_without_warnings_test() ->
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
        ~"COMMENT ON TABLE t IS 'caf\x{e9}\n\ttab'",
        ~"SELECT 1\n\nFROM t"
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

crlf_read_as_lf_test() ->
    in_dir(fun(Dir) ->
        {ok, File} = generate(Dir, #{
            name => "crlf", up => ~"SELECT 1\r\nFROM t;\r\n", down => ~"SELECT 2"
        }),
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

name_required_test() ->
    in_dir(fun(Dir) ->
        ?assertEqual(
            {error, missing_name},
            rebar3_kura_gen_migration:generate(
                Dir, #{name => undefined, up => undefined, down => undefined}, none
            )
        ),
        ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
    end).

invalid_names_refused_test_() ->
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
        "foo\n",
        "foo\x{3b1}",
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

valid_names_taken_test_() ->
    [
        ?_test(in_dir(fun(Dir) -> ?assertMatch({ok, _}, generate(Dir, #{name => Name})) end))
     || Name <- ["a", "events_guard", "v2_guard", "a__b_", lists:duplicate(200, $a)]
    ].

never_overwrites_test() ->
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
                Dir, #{name => "x", up => Missing, down => Missing}, none
            )
        )
    end).

no_statements_refused_test() ->
    in_dir(fun(Dir) ->
        ?assertMatch(
            {error, {no_statements, _}},
            generate(Dir, #{name => "x", up => ~"-- nothing\n;\n", down => ~"SELECT 1"})
        ),
        ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
    end).

not_utf8_refused_test() ->
    in_dir(fun(Dir) ->
        ?assertMatch(
            {error, {not_utf8, _}},
            generate(Dir, #{name => "x", up => <<"SELECT '", 16#e9, "'">>, down => ~"SELECT 1"})
        )
    end).

unterminated_names_line_test() ->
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

up_needs_down_test() ->
    in_dir(fun(Dir) ->
        ?assertEqual(
            {error, missing_down}, generate(Dir, #{name => "x", up => ~"SELECT 1"})
        ),
        ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
    end).

bom_is_stripped_test() ->
    in_dir(fun(Dir) ->
        Sql = <<16#FEFF/utf8, "SELECT 1;\n">>,
        {ok, File} = generate(Dir, #{name => "bom", up => Sql, down => Sql}),
        {ok, Mod} = load(File),
        try
            ?assertEqual([{execute, ~"SELECT 1"}], Mod:up())
        after
            unload(Mod)
        end
    end).

hidden_chars_refused_test_() ->
    [
        ?_test(
            in_dir(fun(Dir) ->
                {error, {control_char, File, Line}} =
                    generate(Dir, #{name => "x", up => ~"SELECT 1;", down => Sql}),
                ?assertEqual({"x_down.sql", Expected}, {filename:basename(File), Line}),
                ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
            end)
        )
     || {Sql, Expected} <- [
            {~"SELECT 1;\nSELECT '\e[2J';", 2},
            {~"SELECT 1;\r\nSELECT 2;\rDROP TABLE t;", 2},
            {~"-- ok\n\nCOMMENT ON TABLE t IS 'a\x{202E}b';", 3},
            {<<"SELECT 1;", 16#FEFF/utf8>>, 1}
        ]
    ].

unsupported_body_refused_test() ->
    in_dir(fun(Dir) ->
        Up =
            ~"SELECT 1;\nCREATE FUNCTION f() RETURNS int LANGUAGE sql\nBEGIN ATOMIC SELECT 1; END;",
        {error, {unsupported_body, File, 2}} =
            generate(Dir, #{name => "x", up => Up, down => ~"DROP FUNCTION f()"}),
        ?assertEqual("x_up.sql", filename:basename(File)),
        ?assertEqual([], rebar3_kura_compile:find_migration_files(Dir))
    end).

%%====================================================================
%% Ordering
%%====================================================================

sorts_last_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m29990101000000_far_future.erl"),
        {ok, File} = generate(Dir, #{name => "events_guard"}),
        ?assertEqual("m29990101000001_events_guard.erl", filename:basename(File)),
        ?assertEqual(File, lists:last(lists:sort(rebar3_kura_compile:find_migration_files(Dir))))
    end).

%%====================================================================
%% Replay
%%====================================================================

execute_only_no_drift_test() ->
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

readable_sql_replayed_test() ->
    in_dir(fun(Dir) ->
        Up = ~"ALTER TABLE events ALTER COLUMN tenant_id SET NOT NULL;",
        Down = ~"ALTER TABLE events ALTER COLUMN tenant_id DROP NOT NULL;",
        {ok, File} = generate(Dir, #{name => "tenant_required", up => Up, down => Down}),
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

provider_writes_app_test() ->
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

provider_asks_app_test() ->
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
        ?_assertEqual(Text, lists:flatten(rebar3_kura_gen_migration:format_error(Reason)))
     || {Reason, Text} <- [
            {missing_name, "--name is required: rebar3 kura gen_migration --name <name>"},
            {missing_down,
                "--up needs --down: give the SQL that undoes it, so the migration can be "
                "rolled back"},
            {
                {invalid_name, "Bad"},
                "invalid migration name \"Bad\": use lower-case snake_case, a letter first, "
                "then letters, digits and _, at most 200 characters"
            },
            {{unreadable, "x.sql", enoent}, "cannot read x.sql: no such file or directory"},
            {{not_utf8, "x.sql"}, "x.sql is not UTF-8"},
            {
                {control_char, "x.sql", 3},
                "x.sql:3: control or bidirectional formatting character, which can hide what "
                "the SQL does; only tab and line break are allowed"
            },
            {
                {unsupported_body, "x.sql", 4},
                "x.sql:4: this statement would be cut at a ; inside its body (BEGIN ATOMIC, a "
                "trigger body without dollar quotes, a ; inside parentheses or a lone END); "
                "the file must be PostgreSQL, with each body in dollar quotes: AS $$ ... $$"
            },
            {{no_statements, "x.sql"}, "x.sql holds no SQL statement"},
            {
                {unterminated, string, "x.sql", 2},
                "x.sql:2: the string literal opened here is never closed"
            },
            {
                {unterminated, identifier, "x.sql", 2},
                "x.sql:2: the quoted identifier opened here is never closed"
            },
            {
                {unterminated, dollar_quote, "x.sql", 2},
                "x.sql:2: the dollar-quoted body opened here is never closed"
            },
            {
                {unterminated, comment, "x.sql", 2},
                "x.sql:2: the block comment opened here is never closed"
            },
            {{exists, "m1_x.erl"}, "m1_x.erl already exists, not overwriting it"},
            {{write_failed, "m1_x.erl", eacces}, "cannot write m1_x.erl: permission denied"},
            {no_app, "no application found"},
            {{choose_app, ["a", "b"]}, "several applications, choose one with --app: a, b"},
            {{unknown_app, "c", ["a", "b"]}, "no application c, choose one of: a, b"}
        ]
    ].

provider_no_app_test() ->
    State = rebar_state:command_parsed_args(rebar_state:new(), {[{name, "events_guard"}], []}),
    ?assertEqual(
        {error, {rebar3_kura_gen_migration, no_app}}, rebar3_kura_gen_migration:do(State)
    ).

%%====================================================================
%% Helpers
%%====================================================================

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
