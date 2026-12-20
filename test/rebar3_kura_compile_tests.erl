-module(rebar3_kura_compile_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("kura/include/kura.hrl").

-define(NOW, {{2026, 12, 20}, {12, 0, 0}}).

%%====================================================================
%% Migration file generation tests
%%
%% These test the generated migration source by writing it to a temp
%% file, compiling it, and verifying the up/0 and down/0 results.
%%====================================================================

generate_create_table_test() ->
    UpOps = [
        {create_table, <<"users">>, [
            #kura_column{name = id, type = id, primary_key = true, nullable = false},
            #kura_column{name = name, type = string, nullable = false}
        ]}
    ],
    DownOps = [{drop_table, <<"users">>}],
    {ok, Mod} = compile_generated_migration("create_users", UpOps, DownOps),
    Up = Mod:up(),
    Down = Mod:down(),
    ?assertMatch([{create_table, <<"users">>, [_, _]}], Up),
    ?assertMatch([{drop_table, <<"users">>}], Down),
    %% Verify column details
    [{create_table, _, [IdCol, NameCol]}] = Up,
    ?assertEqual(id, IdCol#kura_column.name),
    ?assertEqual(true, IdCol#kura_column.primary_key),
    ?assertEqual(false, IdCol#kura_column.nullable),
    ?assertEqual(name, NameCol#kura_column.name),
    ?assertEqual(false, NameCol#kura_column.nullable),
    cleanup_mod(Mod).

generate_create_table_with_constraints_test() ->
    UpOps = [
        {create_table, <<"t">>,
            [#kura_column{name = a, type = integer}, #kura_column{name = b, type = integer}], [
                {primary_key, [a, b]}, {unique, [b]}, {check, <<"a > 0">>}
            ]}
    ],
    DownOps = [{drop_table, <<"t">>}],
    {ok, Mod} = compile_generated_migration("create_t_constraints", UpOps, DownOps),
    try
        ?assertEqual(UpOps, Mod:up()),
        ?assertEqual(DownOps, Mod:down())
    after
        cleanup_mod(Mod)
    end.

derive_description_names_only_a_plain_table_test() ->
    Cols = [#kura_column{name = a, type = integer}],
    [
        ?assertEqual("update_schema", rebar3_kura_compile:derive_description(Ops))
     || Table <- [~"../../x", ~"x).\n-compile(export_all", ~"User Table", ~"", ~"t\n"],
        Ops <- [
            [{create_table, Table, Cols}],
            [{create_table, Table, Cols, []}],
            [{alter_table, Table, [{drop_column, a}]}],
            [{drop_table, Table}]
        ]
    ],
    ?assertEqual(
        "alter_t", rebar3_kura_compile:derive_description([{alter_table, ~"t", [{drop_column, a}]}])
    ),
    ?assertEqual("drop_t", rebar3_kura_compile:derive_description([{drop_table, ~"t"}])).

derive_description_names_a_created_table_test() ->
    Cols = [#kura_column{name = a, type = integer}],
    ?assertEqual(
        "create_t",
        rebar3_kura_compile:derive_description([{create_table, <<"t">>, Cols, [{primary_key, [a]}]}])
    ),
    ?assertEqual(
        "create_t", rebar3_kura_compile:derive_description([{create_table, <<"t">>, Cols}])
    ).

generate_alter_add_column_test() ->
    UpOps = [
        {alter_table, <<"pets">>, [
            {add_column, #kura_column{name = color, type = string}}
        ]}
    ],
    DownOps = [
        {alter_table, <<"pets">>, [
            {drop_column, color}
        ]}
    ],
    {ok, Mod} = compile_generated_migration("alter_pets", UpOps, DownOps),
    ?assertMatch(
        [{alter_table, <<"pets">>, [{add_column, #kura_column{name = color, type = string}}]}],
        Mod:up()
    ),
    ?assertMatch(
        [{alter_table, <<"pets">>, [{drop_column, color}]}],
        Mod:down()
    ),
    cleanup_mod(Mod).

generate_alter_drop_column_test() ->
    UpOps = [{alter_table, <<"t">>, [{drop_column, old}]}],
    DownOps = [{alter_table, <<"t">>, [{add_column, #kura_column{name = old, type = text}}]}],
    {ok, Mod} = compile_generated_migration("alter_t_drop", UpOps, DownOps),
    ?assertMatch([{alter_table, <<"t">>, [{drop_column, old}]}], Mod:up()),
    [{alter_table, <<"t">>, [{add_column, Col}]}] = Mod:down(),
    ?assertEqual(old, Col#kura_column.name),
    ?assertEqual(text, Col#kura_column.type),
    cleanup_mod(Mod).

generate_alter_modify_column_test() ->
    UpOps = [{alter_table, <<"t">>, [{modify_column, age, float}]}],
    DownOps = [{alter_table, <<"t">>, [{modify_column, age, integer}]}],
    {ok, Mod} = compile_generated_migration("alter_t_mod", UpOps, DownOps),
    ?assertMatch([{alter_table, <<"t">>, [{modify_column, age, float}]}], Mod:up()),
    ?assertMatch([{alter_table, <<"t">>, [{modify_column, age, integer}]}], Mod:down()),
    cleanup_mod(Mod).

generate_multiple_ops_test() ->
    UpOps = [
        {create_table, <<"a">>, [#kura_column{name = id, type = id}]},
        {alter_table, <<"b">>, [{add_column, #kura_column{name = x, type = string}}]}
    ],
    DownOps = [
        {drop_table, <<"a">>},
        {alter_table, <<"b">>, [{drop_column, x}]}
    ],
    {ok, Mod} = compile_generated_migration("multi_ops", UpOps, DownOps),
    ?assertEqual(2, length(Mod:up())),
    ?assertEqual(2, length(Mod:down())),
    cleanup_mod(Mod).

generate_column_with_default_test() ->
    UpOps = [
        {create_table, <<"t">>, [
            #kura_column{name = active, type = boolean, default = true}
        ]}
    ],
    DownOps = [{drop_table, <<"t">>}],
    {ok, Mod} = compile_generated_migration("with_default", UpOps, DownOps),
    [{create_table, _, [Col]}] = Mod:up(),
    ?assertEqual(true, Col#kura_column.default),
    cleanup_mod(Mod).

generate_array_type_test() ->
    UpOps = [
        {create_table, <<"t">>, [
            #kura_column{name = tags, type = {array, string}}
        ]}
    ],
    DownOps = [{drop_table, <<"t">>}],
    {ok, Mod} = compile_generated_migration("with_array", UpOps, DownOps),
    [{create_table, _, [Col]}] = Mod:up(),
    ?assertEqual({array, string}, Col#kura_column.type),
    cleanup_mod(Mod).

generate_rename_column_test() ->
    UpOps = [{alter_table, <<"t">>, [{rename_column, old, new}]}],
    DownOps = [{alter_table, <<"t">>, [{rename_column, new, old}]}],
    {ok, Mod} = compile_generated_migration("rename", UpOps, DownOps),
    ?assertMatch([{alter_table, <<"t">>, [{rename_column, old, new}]}], Mod:up()),
    ?assertMatch([{alter_table, <<"t">>, [{rename_column, new, old}]}], Mod:down()),
    cleanup_mod(Mod).

generate_execute_op_test() ->
    SQL = <<"ALTER TABLE \"users\" ALTER COLUMN \"name\" SET NOT NULL">>,
    UpOps = [{execute, SQL}],
    DownOps = [{execute, <<"ALTER TABLE \"users\" ALTER COLUMN \"name\" DROP NOT NULL">>}],
    {ok, Mod} = compile_generated_migration("execute_op", UpOps, DownOps),
    ?assertMatch([{execute, SQL}], Mod:up()),
    cleanup_mod(Mod).

generate_column_with_references_test() ->
    UpOps = [
        {create_table, <<"posts">>, [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{
                name = user_id,
                type = integer,
                references = {<<"users">>, id},
                on_delete = cascade,
                on_update = no_action
            }
        ]}
    ],
    DownOps = [{drop_table, <<"posts">>}],
    {ok, Mod} = compile_generated_migration("with_refs", UpOps, DownOps),
    [{create_table, _, [_, FkCol]}] = Mod:up(),
    ?assertEqual({<<"users">>, id}, FkCol#kura_column.references),
    ?assertEqual(cascade, FkCol#kura_column.on_delete),
    ?assertEqual(no_action, FkCol#kura_column.on_update),
    cleanup_mod(Mod).

%%====================================================================
%% Schema file detection tests
%%====================================================================

is_schema_file_test() ->
    Dir = make_temp_dir(),
    %% Schema file
    SchemaFile = filename:join(Dir, "my_schema.erl"),
    ok = file:write_file(SchemaFile, <<"-module(my_schema).\n-behaviour(kura_schema).\n">>),
    %% Non-schema file
    NonSchema = filename:join(Dir, "my_controller.erl"),
    ok = file:write_file(NonSchema, <<"-module(my_controller).\n-export([index/1]).\n">>),
    %% British spelling
    BritishSchema = filename:join(Dir, "brit_schema.erl"),
    ok = file:write_file(BritishSchema, <<"-module(brit_schema).\n-behaviour(kura_schema).\n">>),
    %% American spelling
    AmericanSchema = filename:join(Dir, "us_schema.erl"),
    ok = file:write_file(AmericanSchema, <<"-module(us_schema).\n-behavior(kura_schema).\n">>),

    ?assert(is_schema_file(SchemaFile)),
    ?assertNot(is_schema_file(NonSchema)),
    ?assert(is_schema_file(BritishSchema)),
    ?assert(is_schema_file(AmericanSchema)),
    cleanup_dir(Dir).

%% Names and SQL reach the generated source from schemas and migration
%% history. Whatever they hold, the module must compile and hand back exactly
%% the operations it was rendered from.
generated_source_round_trips_hostile_text_test_() ->
    Texts = [
        ~"plain",
        ~"quote\"inside",
        ~"back\\slash",
        ~"\\\"",
        ~"tilde~s~p",
        ~"line\nbreak",
        ~"'^\\d+\\n$'",
        ~"x\"), erlang:display(pwned), (\""
    ],
    [
        {binary_to_list(T), ?_test(assert_round_trip(T))}
     || T <- Texts
    ].

assert_round_trip(Text) ->
    Col = #kura_column{name = a, type = string, references = {Text, id}},
    UpOps = [
        {create_table, Text, [Col]},
        {alter_table, Text, [{add_column, Col}]},
        {create_index, Text, [a], #{where => Text}},
        {create_index, Text, Text, [a], [unique, {where, Text}]},
        {execute, Text}
    ],
    DownOps = [{drop_index, Text}, {drop_table, Text}],
    Desc = binary_to_list(binary:encode_hex(crypto:hash(md5, Text))),
    {ok, Mod} = compile_generated_migration("round_trip_" ++ Desc, UpOps, DownOps),
    try
        ?assertEqual(UpOps, Mod:up()),
        ?assertEqual(DownOps, Mod:down())
    after
        cleanup_mod(Mod)
    end.

extension_hint_is_a_commented_first_op_test() ->
    UpOps = [{create_table, ~"items", [#kura_column{name = e, type = {vector, 3}}]}],
    DownOps = [{drop_table, ~"items"}],
    Source = iolist_to_binary(
        rebar3_kura_compile:render_migration("m_test_hint", UpOps, DownOps, [~"vector"])
    ),
    Extension = {execute, ~"CREATE EXTENSION IF NOT EXISTS vector"},
    {ok, Mod} = compile_source("m_test_hint", Source),
    try
        ?assertEqual(UpOps, Mod:up()),
        ?assertEqual(DownOps, Mod:down())
    after
        cleanup_mod(Mod)
    end,
    Uncommented = binary:replace(Source, ~"%% {execute,", ~"{execute,"),
    {ok, Mod2} = compile_source("m_test_hint", Uncommented),
    try
        ?assertEqual([Extension | UpOps], Mod2:up())
    after
        cleanup_mod(Mod2)
    end,
    Plain = iolist_to_binary(
        rebar3_kura_compile:render_migration("m_test_hint", UpOps, DownOps, [])
    ),
    ?assertEqual(nomatch, binary:match(Plain, ~"EXTENSION")).

extension_hint_refuses_a_name_that_could_leave_the_comment_test_() ->
    Ops = [{drop_table, ~"t"}],
    [
        ?_assertError(
            {invalid_extension_name, Name},
            rebar3_kura_compile:render_migration("m_test_bad_ext", Ops, Ops, [Name])
        )
     || Name <- [~"x\ny", ~"x\"", ~"Vector", ~"", ~"a b"]
    ].

generated_source_round_trips_index_options_test() ->
    UpOps = [
        {create_index, ~"m", [e], #{
            using => hnsw,
            opclass => vector_cosine_ops,
            with => #{m => 16, ef_construction => 64},
            name => ~"m_e_cos"
        }}
    ],
    DownOps = [{drop_index, ~"m_e_cos"}],
    {ok, Mod} = compile_generated_migration("round_trip_index_options", UpOps, DownOps),
    try
        ?assertEqual(UpOps, Mod:up()),
        ?assertEqual(DownOps, Mod:down())
    after
        cleanup_mod(Mod)
    end.

%%====================================================================
%% Helpers
%%====================================================================

compile_generated_migration(Desc, UpOps, DownOps) ->
    ModName = "m_test_" ++ Desc,
    compile_source(ModName, rebar3_kura_compile:render_migration(ModName, UpOps, DownOps, [])).

compile_source(ModName, Source) ->
    Dir = make_temp_dir(),
    File = filename:join(Dir, ModName ++ ".erl"),
    ok = file:write_file(File, Source),
    case
        compile:file(File, [
            binary, return_errors, {i, filename:join(code:lib_dir(kura), "include")}
        ])
    of
        {ok, Mod, Bin} when is_atom(Mod), is_binary(Bin) ->
            {module, Mod} = code:load_binary(Mod, File, Bin),
            cleanup_dir(Dir),
            {ok, Mod};
        {ok, Mod, Bin, _Warnings} when is_atom(Mod), is_binary(Bin) ->
            {module, Mod} = code:load_binary(Mod, File, Bin),
            cleanup_dir(Dir),
            {ok, Mod};
        {error, Errors, _} ->
            cleanup_dir(Dir),
            {error, Errors}
    end.

cleanup_mod(Mod) ->
    code:purge(Mod),
    code:delete(Mod).

is_schema_file(File) ->
    {ok, Bin} = file:read_file(File),
    re:run(Bin, "-behaviou?r\\(kura_schema\\)") =/= nomatch.

make_temp_dir() ->
    Dir = filename:join(
        "/tmp", "rebar3_kura_test_" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = filelib:ensure_dir(filename:join(Dir, ".")),
    Dir.

cleanup_dir(Dir) ->
    case filelib:is_dir(Dir) of
        true ->
            {ok, Files} = file:list_dir(Dir),
            [file:delete(filename:join(Dir, F)) || F <- Files],
            file:del_dir(Dir);
        false ->
            ok
    end.

%%====================================================================
%% Formatting generated migrations with the project's erlfmt
%%====================================================================

formatting_ops() ->
    Up = [
        {create_table, ~"post_tags",
            [
                #kura_column{
                    name = post_id,
                    type = bigint,
                    nullable = false,
                    references = {~"posts", id},
                    on_delete = cascade
                },
                #kura_column{name = tag_id, type = bigint, nullable = false}
            ],
            [{primary_key, [post_id, tag_id]}]},
        {alter_table, ~"posts", [{add_column, #kura_column{name = metadata, type = jsonb}}]},
        {create_index, ~"post_tags", [post_id, tag_id], #{unique => true}}
    ],
    Down = [{drop_table, ~"post_tags"}, {alter_table, ~"posts", [{drop_column, metadata}]}],
    {Up, Down}.

formatted_migration_passes_erlfmt_check_test() ->
    {Up, Down} = formatting_ops(),
    Raw = iolist_to_binary(rebar3_kura_compile:render_migration("m_fmt", Up, Down, [])),
    Formatted = rebar3_kura_compile:format_source(Raw, []),
    ?assertNotEqual(Raw, Formatted),
    Chars = binary_to_list(Formatted),
    ?assertEqual({ok, Chars, []}, erlfmt:format_string(Chars, [])).

formatted_migration_keeps_its_operations_test() ->
    {Up, Down} = formatting_ops(),
    Raw = rebar3_kura_compile:render_migration("m_fmt_ops", Up, Down, []),
    {ok, Mod} = compile_source("m_fmt_ops", rebar3_kura_compile:format_source(Raw, [])),
    try
        ?assertEqual(Up, Mod:up()),
        ?assertEqual(Down, Mod:down())
    after
        cleanup_mod(Mod)
    end.

formatting_honours_print_width_test() ->
    {Up, Down} = formatting_ops(),
    Raw = rebar3_kura_compile:render_migration("m_fmt_width", Up, Down, []),
    Wide = rebar3_kura_compile:format_source(Raw, [{print_width, 200}]),
    Lines = string:split(Wide, ~"\n", all),
    ?assert(lists:any(fun(L) -> byte_size(L) > 100 end, Lines)).

formatting_keeps_non_ascii_names_test() ->
    Up = [{create_table, ~"caf\x{e9}", [#kura_column{name = id, type = id, primary_key = true}]}],
    Raw = rebar3_kura_compile:render_migration("m_fmt_utf8", Up, [{drop_table, ~"caf\x{e9}"}], []),
    Formatted = rebar3_kura_compile:format_source(Raw, []),
    ?assertNotEqual(nomatch, binary:match(Formatted, ~"~\"caf\x{e9}\"")).

unparsable_source_is_written_as_rendered_test() ->
    ?assertEqual(~"-module(.\n", rebar3_kura_compile:format_source(~"-module(.\n", [])).

erlfmt_plugin_state(Plugins, Config) ->
    {module, erlfmt} = code:ensure_loaded(erlfmt),
    State = rebar_state:set(rebar_state:new(), project_plugins, Plugins),
    rebar_state:set(State, erlfmt, Config).

erlfmt_opts_reads_print_width_test() ->
    State = erlfmt_plugin_state([{erlfmt, "1.8.0"}], [write, {print_width, 80}, {files, []}]),
    ?assertEqual([{print_width, 80}], rebar3_kura_compile:erlfmt_opts(State)),
    ?assertEqual([], rebar3_kura_compile:erlfmt_opts(erlfmt_plugin_state([erlfmt], []))).

erlfmt_opts_reads_pragma_test() ->
    Opts = fun(Config) ->
        rebar3_kura_compile:erlfmt_opts(erlfmt_plugin_state([erlfmt], Config))
    end,
    ?assertEqual([{pragma, insert}], Opts([write, insert_pragma])),
    ?assertEqual([{pragma, require}], Opts([require_pragma])),
    ?assertEqual([{print_width, 90}, {pragma, delete}], Opts([delete_pragma, {print_width, 90}])).

erlfmt_opts_uses_plugins_too_test() ->
    {module, erlfmt} = code:ensure_loaded(erlfmt),
    State = rebar_state:set(rebar_state:new(), plugins, [{erlfmt, {git, "url", {tag, "v1.8.0"}}}]),
    ?assertEqual([], rebar3_kura_compile:erlfmt_opts(State)).

erlfmt_that_is_not_a_plugin_is_not_used_test() ->
    State = erlfmt_plugin_state([rebar3_kura, rebar3_hex], [{print_width, 80}]),
    ?assertEqual(none, rebar3_kura_compile:erlfmt_opts(State)),
    ?assertEqual(none, rebar3_kura_compile:erlfmt_opts(rebar_state:new())).

insert_pragma_is_honoured_test() ->
    {Up, Down} = formatting_ops(),
    Raw = rebar3_kura_compile:render_migration("m_fmt_pragma", Up, Down, []),
    Out = rebar3_kura_compile:format_source(Raw, [{pragma, insert}]),
    [FirstLine | _] = binary:split(Out, ~"\n"),
    ?assertNotEqual(nomatch, binary:match(FirstLine, ~"@format")).

require_pragma_leaves_source_without_one_as_rendered_test() ->
    {Up, Down} = formatting_ops(),
    Raw = iolist_to_binary(rebar3_kura_compile:render_migration("m_fmt_req", Up, Down, [])),
    ?assertEqual(Raw, rebar3_kura_compile:format_source(Raw, [{pragma, require}])).

no_erlfmt_writes_source_as_rendered_test() ->
    {Up, Down} = formatting_ops(),
    Raw = iolist_to_binary(rebar3_kura_compile:render_migration("m_fmt_none", Up, Down, [])),
    ?assertEqual(Raw, rebar3_kura_compile:format_source(Raw, none)).

report_embedded_warns_for_both_shapes_test() ->
    ok = rebar3_kura_compile:report_embedded([
        {emb_meta, emb_post, skipped},
        {emb_addr, emb_post, {table, ~"addresses"}}
    ]),
    Out = ?capturedOutput,
    ?assertNotEqual(
        nomatch, string:find(Out, "emb_meta is embedded by emb_post, so no table is generated")
    ),
    ?assertNotEqual(
        nomatch,
        string:find(Out, "emb_addr is embedded by emb_post and also declares table \"addresses\"")
    ).

version_is_now_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20250101000000_old.erl"),
        ?assertEqual("20261220120000", rebar3_kura_compile:next_version(Dir, ?NOW))
    end).

version_after_future_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20270101000000_ahead.erl"),
        touch(Dir, "m20261231235959_also_ahead.erl"),
        ?assertEqual("20270101000001", rebar3_kura_compile:next_version(Dir, ?NOW))
    end).

version_steps_past_now_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20261231235959_same_second.erl"),
        ?assertEqual(
            "20270101000000",
            rebar3_kura_compile:next_version(Dir, {{2026, 12, 31}, {23, 59, 59}})
        )
    end).

version_after_non_date_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m20261399000000_not_a_date.erl"),
        touch(Dir, "m20261231000000_real.erl"),
        Next = rebar3_kura_compile:next_version(Dir, ?NOW),
        ?assertEqual("20261399000001", Next),
        ?assert(list_to_integer(Next) > 20261399000000)
    end).

version_ignores_non_versions_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m2027_short.erl"),
        touch(Dir, "m202701010000001_long.erl"),
        touch(Dir, "migration_helpers.erl"),
        ?assertEqual("20261220120000", rebar3_kura_compile:next_version(Dir, ?NOW))
    end).

version_without_dir_test() ->
    ?assertEqual("20261220120000", rebar3_kura_compile:next_version("/nonexistent/dir", ?NOW)).

generated_sorts_last_test() ->
    in_dir(fun(Dir) ->
        touch(Dir, "m29990101000000_far_future.erl"),
        Up = [{execute, ~"SELECT 1"}],
        rebar3_kura_compile:generate_migration(Dir, Up, Up, [], none),
        Files = lists:sort(rebar3_kura_compile:find_migration_files(Dir)),
        ?assertMatch(
            "m29990101000001_" ++ _, filename:basename(lists:last(Files))
        ),
        ?assertEqual(2, length(Files))
    end).

in_dir(Fun) ->
    Dir = make_temp_dir(),
    try
        Fun(Dir)
    after
        cleanup_dir(Dir)
    end.

touch(Dir, Name) ->
    ok = file:write_file(filename:join(Dir, Name), ~"").
