-module(rebar3_kura_sql_tests).

-include_lib("eunit/include/eunit.hrl").

split(Sql) ->
    {ok, Statements} = rebar3_kura_sql:statements(Sql),
    Statements.

splits_at_semicolon_test() ->
    ?assertEqual([~"SELECT 1", ~"SELECT 2"], split(~"SELECT 1;\nSELECT 2;\n")).

last_needs_no_semicolon_test() ->
    ?assertEqual([~"SELECT 1", ~"SELECT 2"], split(~"SELECT 1; SELECT 2")).

empty_statements_dropped_test() ->
    ?assertEqual([~"SELECT 1"], split(~";;\n  SELECT 1 ;\n;\n")),
    ?assertEqual([], split(~"")),
    ?assertEqual([], split(~"-- only a comment\n/* and another */\n")).

semicolon_in_string_test() ->
    ?assertEqual(
        [~"COMMENT ON TABLE t IS 'a; b'", ~"SELECT 2"],
        split(~"COMMENT ON TABLE t IS 'a; b'; SELECT 2")
    ).

doubled_quote_kept_test() ->
    ?assertEqual([~"SELECT 'it''s; here'"], split(~"SELECT 'it''s; here';")).

escape_string_backslash_test() ->
    ?assertEqual([~"SELECT E'a\\'; b'", ~"SELECT 2"], split(~"SELECT E'a\\'; b'; SELECT 2")).

plain_backslash_test() ->
    ?assertEqual([~"SELECT 'a\\'", ~"SELECT 2"], split(~"SELECT 'a\\'; SELECT 2")).

e_ending_word_test() ->
    ?assertEqual([~"SELECT name'a\\'", ~"SELECT 2"], split(~"SELECT name'a\\'; SELECT 2")).

semicolon_in_identifier_test() ->
    ?assertEqual(
        [~"GRANT SELECT ON \"we;ird\"\"t\" TO r", ~"SELECT 2"],
        split(~"GRANT SELECT ON \"we;ird\"\"t\" TO r; SELECT 2")
    ).

dollar_body_one_statement_test() ->
    Function =
        ~"CREATE FUNCTION f() RETURNS trigger LANGUAGE plpgsql AS $$\nBEGIN\n  RAISE EXCEPTION 'no'; -- why\n  RETURN NEW;\nEND\n$$",
    ?assertEqual([Function, ~"SELECT 2"], split(<<Function/binary, ";\nSELECT 2;">>)).

tagged_dollar_quote_test() ->
    Body = ~"DO $fn$ BEGIN PERFORM $$;$$; END $fn$",
    ?assertEqual([Body, ~"SELECT 2"], split(<<Body/binary, "; SELECT 2">>)).

positional_parameter_test() ->
    ?assertEqual(
        [~"PREPARE p AS SELECT $1", ~"SELECT 2"], split(~"PREPARE p AS SELECT $1; SELECT 2")
    ).

dollar_inside_word_test() ->
    ?assertEqual([~"SELECT a$b$", ~"SELECT 2"], split(~"SELECT a$b$; SELECT 2")).

comment_lines_dropped_test() ->
    ?assertEqual(
        [~"CREATE TRIGGER t\n  BEFORE INSERT ON events\n  FOR EACH ROW EXECUTE FUNCTION f()"],
        split(
            ~"-- guard\nCREATE TRIGGER t\n  -- inside\n  BEFORE INSERT ON events -- trailing\n  FOR EACH ROW EXECUTE FUNCTION f();"
        )
    ).

semicolon_in_comment_test() ->
    ?assertEqual([~"SELECT 1"], split(~"SELECT 1 -- a; b\n;")),
    ?assertEqual([~"SELECT 1"], split(~"SELECT /* a; b */1;")).

block_comment_spacing_test() ->
    ?assertEqual([~"SELECT a b"], split(~"SELECT a/* x */b")).

block_comments_nest_test() ->
    ?assertEqual([~"SELECT 1"], split(~"/* a /* b; */ c; */\nSELECT 1;")).

unterminated_line_test_() ->
    [
        ?_assertEqual(
            {error, {unterminated, string, 2}}, rebar3_kura_sql:statements(~"SELECT 1;\nSELECT 'a;")
        ),
        ?_assertEqual(
            {error, {unterminated, identifier, 1}}, rebar3_kura_sql:statements(~"SELECT \"a")
        ),
        ?_assertEqual(
            {error, {unterminated, dollar_quote, 3}},
            rebar3_kura_sql:statements(~"\n\nDO $x$ BEGIN END $$;")
        ),
        ?_assertEqual(
            {error, {unterminated, comment, 1}}, rebar3_kura_sql:statements(~"/* /* */ SELECT 1;")
        )
    ].

non_ascii_kept_test() ->
    ?assertEqual(
        [~"COMMENT ON TABLE t IS 'caf\x{e9}'"],
        split(~"COMMENT ON TABLE t IS 'caf\x{e9}';")
    ).

line_comment_at_eof_test() ->
    ?assertEqual([~"SELECT 1"], split(~"SELECT 1 -- done")),
    ?assertEqual([~"SELECT 1"], split(~"SELECT 1;\n-- done")).

block_comment_at_eof_test() ->
    ?assertEqual([~"SELECT 1"], split(~"SELECT 1 /* done */")),
    ?assertEqual([~"SELECT 1"], split(~"SELECT 1;\n/* done; */")).

blanks_after_leading_comment_test() ->
    ?assertEqual([~"SELECT 1"], split(~"/* head */   \n\t\n  SELECT 1;")).

escape_string_at_start_test() ->
    ?assertEqual([~"E'a\\'; b'", ~"SELECT 2"], split(~"E'a\\'; b'; SELECT 2")).

dollar_quote_at_start_test() ->
    ?assertEqual([~"$$a; b$$", ~"SELECT 2"], split(~"$$a; b$$; SELECT 2")).

unsupported_body_test_() ->
    [
        ?_assertEqual({error, {unsupported_body, Line}}, rebar3_kura_sql:statements(Sql))
     || {Sql, Line} <- [
            {
                ~"SELECT 1;\nCREATE FUNCTION f() RETURNS int LANGUAGE sql\nBEGIN ATOMIC\n  SELECT 1;\nEND;",
                2
            },
            {~"create function f() returns int begin atomic select 1; end", 1},
            {~"CREATE TRIGGER t AFTER INSERT ON a BEGIN\n  DELETE FROM b;\nEND;", 1},
            {~"CREATE TEMP TRIGGER t AFTER INSERT ON a BEGIN SELECT 1; END", 1},
            {~"CREATE RULE r AS ON INSERT TO a DO (INSERT INTO b VALUES (1); DELETE FROM c);", 1},
            {~"SELECT 1;\n\n  end;", 3},
            {~"SELECT (1;", 1},
            {~"SELECT 1);", 1}
        ]
    ].

supported_body_test_() ->
    [
        ?_assertMatch({ok, [_]}, rebar3_kura_sql:statements(Sql))
     || Sql <- [
            ~"CREATE FUNCTION f() RETURNS int AS $$ BEGIN ATOMIC; END $$ LANGUAGE sql",
            ~"CREATE FUNCTION f() RETURNS trigger AS $$ BEGIN RETURN NEW; END $$ LANGUAGE plpgsql",
            ~"CREATE TRIGGER t BEFORE INSERT ON a FOR EACH ROW EXECUTE FUNCTION f()",
            ~"CREATE RULE r AS ON INSERT TO a DO ALSO NOTIFY a",
            ~"COMMENT ON TABLE a IS 'end'",
            ~"SELECT ')' -- (\n",
            ~"SELECT \"(\" FROM a",
            ~"SELECT 'END'"
        ]
    ].

code_blanks_quoted_text_test() ->
    ?assertEqual(
        {ok, [~"CREATE FUNCTION \"\"() AS $f$$f$ LANGUAGE sql", ~"COMMENT ON TABLE t IS E''"]},
        rebar3_kura_sql:code(
            ~"CREATE FUNCTION \"f;\"() AS $f$ DROP x CASCADE; $f$ LANGUAGE sql; COMMENT ON TABLE t IS E'it\\'s'"
        )
    ).

code_keeps_errors_test() ->
    ?assertEqual({error, {unterminated, string, 1}}, rebar3_kura_sql:code(~"SELECT 'a")).
