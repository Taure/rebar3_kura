-module(rebar3_kura_sql_tests).

-include_lib("eunit/include/eunit.hrl").

split(Sql) ->
    {ok, Statements} = rebar3_kura_sql:statements(Sql),
    Statements.

splits_at_each_semicolon_test() ->
    ?assertEqual([~"SELECT 1", ~"SELECT 2"], split(~"SELECT 1;\nSELECT 2;\n")).

last_statement_needs_no_semicolon_test() ->
    ?assertEqual([~"SELECT 1", ~"SELECT 2"], split(~"SELECT 1; SELECT 2")).

empty_statements_are_left_out_test() ->
    ?assertEqual([~"SELECT 1"], split(~";;\n  SELECT 1 ;\n;\n")),
    ?assertEqual([], split(~"")),
    ?assertEqual([], split(~"-- only a comment\n/* and another */\n")).

semicolon_in_a_string_test() ->
    ?assertEqual(
        [~"COMMENT ON TABLE t IS 'a; b'", ~"SELECT 2"],
        split(~"COMMENT ON TABLE t IS 'a; b'; SELECT 2")
    ).

doubled_quote_stays_in_the_string_test() ->
    ?assertEqual([~"SELECT 'it''s; here'"], split(~"SELECT 'it''s; here';")).

escape_string_takes_a_backslash_quote_test() ->
    ?assertEqual([~"SELECT E'a\\'; b'", ~"SELECT 2"], split(~"SELECT E'a\\'; b'; SELECT 2")).

backslash_in_a_plain_string_is_not_an_escape_test() ->
    ?assertEqual([~"SELECT 'a\\'", ~"SELECT 2"], split(~"SELECT 'a\\'; SELECT 2")).

e_at_the_end_of_a_word_is_not_an_escape_prefix_test() ->
    ?assertEqual([~"SELECT name'a\\'", ~"SELECT 2"], split(~"SELECT name'a\\'; SELECT 2")).

semicolon_in_a_quoted_identifier_test() ->
    ?assertEqual(
        [~"GRANT SELECT ON \"we;ird\"\"t\" TO r", ~"SELECT 2"],
        split(~"GRANT SELECT ON \"we;ird\"\"t\" TO r; SELECT 2")
    ).

dollar_quoted_body_is_one_statement_test() ->
    Function =
        ~"CREATE FUNCTION f() RETURNS trigger LANGUAGE plpgsql AS $$\nBEGIN\n  RAISE EXCEPTION 'no'; -- why\n  RETURN NEW;\nEND\n$$",
    ?assertEqual([Function, ~"SELECT 2"], split(<<Function/binary, ";\nSELECT 2;">>)).

tagged_dollar_quote_ends_only_at_its_tag_test() ->
    Body = ~"DO $fn$ BEGIN PERFORM $$;$$; END $fn$",
    ?assertEqual([Body, ~"SELECT 2"], split(<<Body/binary, "; SELECT 2">>)).

positional_parameter_is_not_a_dollar_quote_test() ->
    ?assertEqual(
        [~"PREPARE p AS SELECT $1", ~"SELECT 2"], split(~"PREPARE p AS SELECT $1; SELECT 2")
    ).

dollar_inside_a_word_is_not_a_dollar_quote_test() ->
    ?assertEqual([~"SELECT a$b$", ~"SELECT 2"], split(~"SELECT a$b$; SELECT 2")).

comment_lines_go_with_their_line_test() ->
    ?assertEqual(
        [~"CREATE TRIGGER t\n  BEFORE INSERT ON events\n  FOR EACH ROW EXECUTE FUNCTION f()"],
        split(
            ~"-- guard\nCREATE TRIGGER t\n  -- inside\n  BEFORE INSERT ON events -- trailing\n  FOR EACH ROW EXECUTE FUNCTION f();"
        )
    ).

semicolon_in_a_comment_does_not_split_test() ->
    ?assertEqual([~"SELECT 1"], split(~"SELECT 1 -- a; b\n;")),
    ?assertEqual([~"SELECT 1"], split(~"SELECT /* a; b */1;")).

block_comment_between_tokens_leaves_a_space_test() ->
    ?assertEqual([~"SELECT a b"], split(~"SELECT a/* x */b")).

block_comments_nest_test() ->
    ?assertEqual([~"SELECT 1"], split(~"/* a /* b; */ c; */\nSELECT 1;")).

unterminated_is_reported_with_the_line_it_opened_on_test_() ->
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

non_ascii_text_is_kept_test() ->
    ?assertEqual(
        [~"COMMENT ON TABLE t IS 'caf\x{e9}'"],
        split(~"COMMENT ON TABLE t IS 'caf\x{e9}';")
    ).
