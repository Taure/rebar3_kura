-module(kura_schema_diff_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("kura/include/kura.hrl").

cols(State) -> maps:get(columns, State).
idxs(State) -> maps:get(indexes, State).

%%====================================================================
%% build_db_state tests
%%====================================================================

build_db_state_empty_test() ->
    State = kura_schema_diff:build_db_state([]),
    ?assertEqual(#{}, maps:get(columns, State)),
    ?assertEqual(#{}, maps:get(indexes, State)),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

build_db_state_create_table_test() ->
    stunt:new(m_create, [non_strict]),
    stunt:expect(m_create, up, fun() ->
        [
            {create_table, <<"pets">>, [
                #kura_column{name = id, type = id, primary_key = true},
                #kura_column{name = name, type = string}
            ]}
        ]
    end),
    State = cols(kura_schema_diff:build_db_state([m_create])),
    ?assert(maps:is_key(<<"pets">>, State)),
    ?assertEqual(2, length(maps:get(<<"pets">>, State))),
    stunt:unload(m_create).

build_db_state_alter_table_test() ->
    stunt:new(m_a_create, [non_strict]),
    stunt:new(m_b_alter, [non_strict]),
    stunt:expect(m_a_create, up, fun() ->
        [
            {create_table, <<"pets">>, [
                #kura_column{name = id, type = id}
            ]}
        ]
    end),
    stunt:expect(m_b_alter, up, fun() ->
        [
            {alter_table, <<"pets">>, [
                {add_column, #kura_column{name = age, type = integer}}
            ]}
        ]
    end),
    State = cols(kura_schema_diff:build_db_state([m_a_create, m_b_alter])),
    Cols = maps:get(<<"pets">>, State),
    ?assertEqual(2, length(Cols)),
    Names = [C#kura_column.name || C <- Cols],
    ?assert(lists:member(age, Names)),
    stunt:unload([m_a_create, m_b_alter]).

build_db_state_drop_table_test() ->
    stunt:new(m_create3, [non_strict]),
    stunt:new(m_drop, [non_strict]),
    stunt:expect(m_create3, up, fun() ->
        [{create_table, <<"tmp">>, [#kura_column{name = id, type = id}]}]
    end),
    stunt:expect(m_drop, up, fun() ->
        [{drop_table, <<"tmp">>}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_create3, m_drop])),
    ?assertNot(maps:is_key(<<"tmp">>, State)),
    stunt:unload([m_create3, m_drop]).

build_db_state_drop_column_test() ->
    stunt:new(m_create4, [non_strict]),
    stunt:new(m_dropcol, [non_strict]),
    stunt:expect(m_create4, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = id, type = id},
                #kura_column{name = old, type = string}
            ]}
        ]
    end),
    stunt:expect(m_dropcol, up, fun() ->
        [{alter_table, <<"t">>, [{drop_column, old}]}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_create4, m_dropcol])),
    Cols = maps:get(<<"t">>, State),
    ?assertEqual(1, length(Cols)),
    ?assertEqual(id, (hd(Cols))#kura_column.name),
    stunt:unload([m_create4, m_dropcol]).

build_db_state_skips_index_ops_test() ->
    stunt:new(m_idx, [non_strict]),
    stunt:expect(m_idx, up, fun() ->
        [
            {create_table, <<"t">>, [#kura_column{name = id, type = id}]},
            {create_index, <<"idx_t_id">>, <<"t">>, [id], []},
            {execute, <<"SELECT 1">>}
        ]
    end),
    State = cols(kura_schema_diff:build_db_state([m_idx])),
    ?assertEqual(1, length(maps:get(<<"t">>, State))),
    stunt:unload(m_idx).

build_db_state_rename_column_test() ->
    stunt:new(m_rc_create, [non_strict]),
    stunt:new(m_rc_rename, [non_strict]),
    stunt:expect(m_rc_create, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = id, type = id},
                #kura_column{name = old_name, type = string}
            ]}
        ]
    end),
    stunt:expect(m_rc_rename, up, fun() ->
        [{alter_table, <<"t">>, [{rename_column, old_name, new_name}]}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_rc_create, m_rc_rename])),
    Cols = maps:get(<<"t">>, State),
    Names = [C#kura_column.name || C <- Cols],
    ?assert(lists:member(new_name, Names)),
    ?assertNot(lists:member(old_name, Names)),
    stunt:unload([m_rc_create, m_rc_rename]).

build_db_state_modify_column_test() ->
    stunt:new(m_mc_create, [non_strict]),
    stunt:new(m_mc_modify, [non_strict]),
    stunt:expect(m_mc_create, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = id, type = id},
                #kura_column{name = age, type = integer}
            ]}
        ]
    end),
    stunt:expect(m_mc_modify, up, fun() ->
        [{alter_table, <<"t">>, [{modify_column, age, float}]}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_mc_create, m_mc_modify])),
    [_, AgeCol] = maps:get(<<"t">>, State),
    ?assertEqual(float, AgeCol#kura_column.type),
    stunt:unload([m_mc_create, m_mc_modify]).

build_db_state_multiple_tables_test() ->
    stunt:new(m_multi, [non_strict]),
    stunt:expect(m_multi, up, fun() ->
        [
            {create_table, <<"users">>, [#kura_column{name = id, type = id}]},
            {create_table, <<"posts">>, [
                #kura_column{name = id, type = id},
                #kura_column{name = user_id, type = integer}
            ]}
        ]
    end),
    State = cols(kura_schema_diff:build_db_state([m_multi])),
    ?assertEqual(2, maps:size(State)),
    ?assertEqual(1, length(maps:get(<<"users">>, State))),
    ?assertEqual(2, length(maps:get(<<"posts">>, State))),
    stunt:unload(m_multi).

build_db_state_multiple_alters_same_table_test() ->
    stunt:new(m_maa_create, [non_strict]),
    stunt:new(m_mab_alter1, [non_strict]),
    stunt:new(m_mac_alter2, [non_strict]),
    stunt:expect(m_maa_create, up, fun() ->
        [{create_table, <<"t">>, [#kura_column{name = id, type = id}]}]
    end),
    stunt:expect(m_mab_alter1, up, fun() ->
        [{alter_table, <<"t">>, [{add_column, #kura_column{name = a, type = string}}]}]
    end),
    stunt:expect(m_mac_alter2, up, fun() ->
        [{alter_table, <<"t">>, [{add_column, #kura_column{name = b, type = integer}}]}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_maa_create, m_mab_alter1, m_mac_alter2])),
    Cols = maps:get(<<"t">>, State),
    ?assertEqual(3, length(Cols)),
    stunt:unload([m_maa_create, m_mab_alter1, m_mac_alter2]).

build_db_state_alter_nonexistent_table_test() ->
    %% Altering a table that doesn't exist yet (edge case) — should create empty then add
    stunt:new(m_ghost, [non_strict]),
    stunt:expect(m_ghost, up, fun() ->
        [{alter_table, <<"ghost">>, [{add_column, #kura_column{name = x, type = string}}]}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_ghost])),
    ?assertEqual([#kura_column{name = x, type = string}], maps:get(<<"ghost">>, State)),
    stunt:unload(m_ghost).

%%====================================================================
%% build_desired_state tests
%%====================================================================

build_desired_state_test() ->
    stunt:new(test_schema, [non_strict]),
    stunt:expect(test_schema, table, fun() -> <<"users">> end),
    stunt:expect(test_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true, nullable = false},
            #kura_field{name = name, type = string},
            #kura_field{name = display, type = string, virtual = true}
        ]
    end),
    State = cols(kura_schema_diff:build_desired_state([test_schema])),
    Cols = maps:get(<<"users">>, State),
    %% Virtual field excluded
    ?assertEqual(2, length(Cols)),
    Names = [C#kura_column.name || C <- Cols],
    ?assertNot(lists:member(display, Names)),
    stunt:unload(test_schema).

build_desired_state_empty_test() ->
    ?assertEqual(
        #{columns => #{}, indexes => #{}, keys => #{}, unsupported => [], embedded => []},
        kura_schema_diff:build_desired_state([])
    ).

build_desired_state_multiple_schemas_test() ->
    stunt:new(schema_a, [non_strict]),
    stunt:new(schema_b, [non_strict]),
    stunt:expect(schema_a, table, fun() -> <<"a">> end),
    stunt:expect(schema_a, fields, fun() -> [#kura_field{name = id, type = id}] end),
    stunt:expect(schema_b, table, fun() -> <<"b">> end),
    stunt:expect(schema_b, fields, fun() ->
        [#kura_field{name = id, type = id}, #kura_field{name = x, type = string}]
    end),
    State = cols(kura_schema_diff:build_desired_state([schema_a, schema_b])),
    ?assertEqual(2, maps:size(State)),
    ?assertEqual(1, length(maps:get(<<"a">>, State))),
    ?assertEqual(2, length(maps:get(<<"b">>, State))),
    stunt:unload([schema_a, schema_b]).

build_desired_state_all_virtual_test() ->
    stunt:new(schema_virt, [non_strict]),
    stunt:expect(schema_virt, table, fun() -> <<"v">> end),
    stunt:expect(schema_virt, fields, fun() ->
        [
            #kura_field{name = x, type = string, virtual = true},
            #kura_field{name = y, type = integer, virtual = true}
        ]
    end),
    State = cols(kura_schema_diff:build_desired_state([schema_virt])),
    ?assertEqual([], maps:get(<<"v">>, State)),
    stunt:unload(schema_virt).

build_desired_state_preserves_defaults_test() ->
    stunt:new(schema_def, [non_strict]),
    stunt:expect(schema_def, table, fun() -> <<"t">> end),
    stunt:expect(schema_def, fields, fun() ->
        [#kura_field{name = active, type = boolean, default = true}]
    end),
    State = cols(kura_schema_diff:build_desired_state([schema_def])),
    [Col] = maps:get(<<"t">>, State),
    ?assertEqual(true, Col#kura_column.default),
    stunt:unload(schema_def).

%%====================================================================
%% diff tests
%%====================================================================

diff_no_changes_test() ->
    Cols = [#kura_column{name = id, type = id}, #kura_column{name = name, type = string}],
    Db = #{<<"t">> => Cols},
    Desired = #{<<"t">> => Cols},
    ?assertEqual({[], []}, kura_schema_diff:diff(Db, Desired)).

diff_both_empty_test() ->
    ?assertEqual({[], []}, kura_schema_diff:diff(#{}, #{})).

diff_new_table_test() ->
    Cols = [#kura_column{name = id, type = id}, #kura_column{name = name, type = string}],
    {Up, Down} = kura_schema_diff:diff(#{}, #{<<"users">> => Cols}),
    ?assertMatch([{create_table, <<"users">>, _}], Up),
    ?assertMatch([{drop_table, <<"users">>}], Down).

diff_new_table_preserves_columns_test() ->
    Cols = [
        #kura_column{name = id, type = id, primary_key = true, nullable = false},
        #kura_column{name = email, type = string, nullable = false}
    ],
    {[{create_table, <<"users">>, CreatedCols}], _} = kura_schema_diff:diff(#{}, #{
        <<"users">> => Cols
    }),
    ?assertEqual(Cols, CreatedCols).

diff_multiple_new_tables_test() ->
    A = [#kura_column{name = id, type = id}],
    B = [#kura_column{name = id, type = id}],
    {Up, Down} = kura_schema_diff:diff(#{}, #{<<"a">> => A, <<"b">> => B}),
    ?assertEqual(2, length(Up)),
    ?assertEqual(2, length(Down)),
    %% Tables sorted alphabetically
    ?assertMatch([{create_table, <<"a">>, _}, {create_table, <<"b">>, _}], Up).

diff_add_column_test() ->
    DbCols = [#kura_column{name = id, type = id}],
    DesiredCols = [#kura_column{name = id, type = id}, #kura_column{name = age, type = integer}],
    {Up, Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch([{alter_table, <<"t">>, [{add_column, #kura_column{name = age}}]}], Up),
    ?assertMatch([{alter_table, <<"t">>, [{drop_column, age}]}], Down).

diff_add_multiple_columns_test() ->
    DbCols = [#kura_column{name = id, type = id}],
    DesiredCols = [
        #kura_column{name = id, type = id},
        #kura_column{name = age, type = integer},
        #kura_column{name = name, type = string}
    ],
    {[{alter_table, <<"t">>, Ops}], _} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{
        <<"t">> => DesiredCols
    }),
    AddedNames = [N || {add_column, #kura_column{name = N}} <- Ops],
    ?assertEqual([age, name], lists:sort(AddedNames)).

diff_drop_column_test() ->
    DbCols = [#kura_column{name = id, type = id}, #kura_column{name = old, type = string}],
    DesiredCols = [#kura_column{name = id, type = id}],
    {Up, Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch([{alter_table, <<"t">>, [{drop_column, old}]}], Up),
    ?assertMatch([{alter_table, <<"t">>, [{add_column, #kura_column{name = old}}]}], Down).

diff_type_change_test() ->
    DbCols = [#kura_column{name = id, type = id}, #kura_column{name = age, type = integer}],
    DesiredCols = [#kura_column{name = id, type = id}, #kura_column{name = age, type = float}],
    {Up, Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch([{alter_table, <<"t">>, [{modify_column, age, float}]}], Up),
    ?assertMatch([{alter_table, <<"t">>, [{modify_column, age, integer}]}], Down).

diff_multiple_type_changes_test() ->
    DbCols = [#kura_column{name = a, type = integer}, #kura_column{name = b, type = string}],
    DesiredCols = [#kura_column{name = a, type = float}, #kura_column{name = b, type = text}],
    {[{alter_table, <<"t">>, Ops}], _} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{
        <<"t">> => DesiredCols
    }),
    ?assertEqual(2, length(Ops)),
    ?assert(lists:member({modify_column, a, float}, Ops)),
    ?assert(lists:member({modify_column, b, text}, Ops)).

diff_combined_add_drop_modify_test() ->
    DbCols = [
        #kura_column{name = id, type = id},
        #kura_column{name = old, type = string},
        #kura_column{name = age, type = integer}
    ],
    DesiredCols = [
        #kura_column{name = id, type = id},
        #kura_column{name = new, type = boolean},
        #kura_column{name = age, type = float}
    ],
    {[{alter_table, <<"t">>, Ops}], [_]} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{
        <<"t">> => DesiredCols
    }),
    ?assert(
        lists:any(
            fun
                ({add_column, #kura_column{name = new}}) -> true;
                (_) -> false
            end,
            Ops
        )
    ),
    ?assert(lists:member({drop_column, old}, Ops)),
    ?assert(lists:member({modify_column, age, float}, Ops)).

diff_multiple_changes_test() ->
    DbCols = [#kura_column{name = id, type = id}, #kura_column{name = old, type = string}],
    DesiredCols = [#kura_column{name = id, type = id}, #kura_column{name = new, type = integer}],
    {Up, _Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertEqual(1, length(Up)),
    [{alter_table, <<"t">>, AlterOps}] = Up,
    ?assert(
        lists:any(
            fun
                ({add_column, #kura_column{name = new}}) -> true;
                (_) -> false
            end,
            AlterOps
        )
    ),
    ?assert(
        lists:any(
            fun
                ({drop_column, old}) -> true;
                (_) -> false
            end,
            AlterOps
        )
    ).

diff_multi_table_test() ->
    Db = #{<<"a">> => [#kura_column{name = id, type = id}]},
    Desired = #{
        <<"a">> => [#kura_column{name = id, type = id}, #kura_column{name = x, type = string}],
        <<"b">> => [#kura_column{name = id, type = id}]
    },
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertEqual(2, length(Up)),
    HasCreate = lists:any(
        fun
            ({create_table, <<"b">>, _}) -> true;
            (_) -> false
        end,
        Up
    ),
    HasAlter = lists:any(
        fun
            ({alter_table, <<"a">>, _}) -> true;
            (_) -> false
        end,
        Up
    ),
    ?assert(HasCreate),
    ?assert(HasAlter),
    ?assertEqual(2, length(Down)).

diff_does_not_drop_tables_test() ->
    %% Tables in DB but not in desired should NOT generate drop_table
    Db = #{
        <<"old">> => [#kura_column{name = id, type = id}],
        <<"keep">> => [#kura_column{name = id, type = id}]
    },
    Desired = #{<<"keep">> => [#kura_column{name = id, type = id}]},
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    %% No drop_table for "old"
    ?assertEqual({[], []}, {Up, Down}).

diff_table_in_db_not_in_desired_ignored_test() ->
    Db = #{<<"orphan">> => [#kura_column{name = id, type = id}]},
    ?assertEqual({[], []}, kura_schema_diff:diff(Db, #{})).

diff_array_type_test() ->
    DbCols = [#kura_column{name = tags, type = {array, string}}],
    DesiredCols = [#kura_column{name = tags, type = {array, integer}}],
    {[{alter_table, <<"t">>, [{modify_column, tags, {array, integer}}]}], _} =
        kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}).

diff_nullable_change_test() ->
    DbCols = [
        #kura_column{name = id, type = id},
        #kura_column{name = name, type = string, nullable = true}
    ],
    DesiredCols = [
        #kura_column{name = id, type = id},
        #kura_column{name = name, type = string, nullable = false}
    ],
    {Up, Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch([{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"name\" SET NOT NULL">>}], Up),
    ?assertMatch([{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"name\" DROP NOT NULL">>}], Down).

diff_default_change_test() ->
    DbCols = [#kura_column{name = active, type = boolean, default = undefined}],
    DesiredCols = [#kura_column{name = active, type = boolean, default = true}],
    {Up, Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch([{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"active\" SET DEFAULT true">>}], Up),
    ?assertMatch([{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"active\" DROP DEFAULT">>}], Down).

diff_default_removal_test() ->
    DbCols = [#kura_column{name = active, type = boolean, default = true}],
    DesiredCols = [#kura_column{name = active, type = boolean, default = undefined}],
    {Up, Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch([{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"active\" DROP DEFAULT">>}], Up),
    ?assertMatch(
        [{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"active\" SET DEFAULT true">>}], Down
    ).

diff_default_escapes_embedded_single_quote_test() ->
    DbCols = [#kura_column{name = note, type = string, default = undefined}],
    DesiredCols = [#kura_column{name = note, type = string, default = <<"O'Brien">>}],
    {Up, _Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assertMatch(
        [{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"note\" SET DEFAULT 'O''Brien'">>}],
        Up
    ).

diff_doubles_an_embedded_double_quote_in_identifiers_test() ->
    DbCols = [#kura_column{name = active, type = boolean, default = undefined}],
    DesiredCols = [#kura_column{name = active, type = boolean, default = true}],
    {Up, _Down} = kura_schema_diff:diff(
        #{<<"ev\"il">> => DbCols}, #{<<"ev\"il">> => DesiredCols}
    ),
    ?assertMatch(
        [
            {execute, <<"ALTER TABLE \"ev\"\"il\" ALTER COLUMN \"active\" SET DEFAULT true">>}
        ],
        Up
    ).

diff_nullable_change_quotes_identifiers_test() ->
    DbCols = [#kura_column{name = name, type = string, nullable = true}],
    DesiredCols = [#kura_column{name = name, type = string, nullable = false}],
    {Up, _Down} = kura_schema_diff:diff(
        #{<<"ev\"il">> => DbCols}, #{<<"ev\"il">> => DesiredCols}
    ),
    ?assertMatch(
        [{execute, <<"ALTER TABLE \"ev\"\"il\" ALTER COLUMN \"name\" SET NOT NULL">>}],
        Up
    ).

diff_combined_type_and_nullable_test() ->
    DbCols = [#kura_column{name = age, type = integer, nullable = true}],
    DesiredCols = [#kura_column{name = age, type = float, nullable = false}],
    {Up, _Down} = kura_schema_diff:diff(#{<<"t">> => DbCols}, #{<<"t">> => DesiredCols}),
    ?assert(
        lists:any(
            fun
                ({alter_table, _, [{modify_column, age, float}]}) -> true;
                (_) -> false
            end,
            Up
        )
    ),
    ?assert(
        lists:any(
            fun
                ({execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"age\" SET NOT NULL">>}) -> true;
                (_) -> false
            end,
            Up
        )
    ).

build_db_state_nullable_replay_test() ->
    stunt:new(m_nra_create, [non_strict]),
    stunt:new(m_nrb_alter, [non_strict]),
    stunt:expect(m_nra_create, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = id, type = id},
                #kura_column{name = name, type = string, nullable = true}
            ]}
        ]
    end),
    stunt:expect(m_nrb_alter, up, fun() ->
        [{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"name\" SET NOT NULL">>}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_nra_create, m_nrb_alter])),
    [_, NameCol] = maps:get(<<"t">>, State),
    ?assertEqual(false, NameCol#kura_column.nullable),
    stunt:unload([m_nra_create, m_nrb_alter]).

build_db_state_default_replay_test() ->
    stunt:new(m_dra_create, [non_strict]),
    stunt:new(m_drb_alter, [non_strict]),
    stunt:expect(m_dra_create, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = active, type = boolean}
            ]}
        ]
    end),
    stunt:expect(m_drb_alter, up, fun() ->
        [{execute, <<"ALTER TABLE \"t\" ALTER COLUMN \"active\" SET DEFAULT true">>}]
    end),
    State = cols(kura_schema_diff:build_db_state([m_dra_create, m_drb_alter])),
    [Col] = maps:get(<<"t">>, State),
    ?assertEqual(true, Col#kura_column.default),
    stunt:unload([m_dra_create, m_drb_alter]).

diff_down_ops_are_reversible_test() ->
    %% Applying up then down should return to original state
    DbCols = [#kura_column{name = id, type = id}],
    DesiredCols = [
        #kura_column{name = id, type = id},
        #kura_column{name = x, type = string},
        #kura_column{name = y, type = integer}
    ],
    Db = #{<<"t">> => DbCols},
    Desired = #{<<"t">> => DesiredCols},
    {UpOps, DownOps} = kura_schema_diff:diff(Db, Desired),
    %% Simulate applying up, then down, should get back to Db state
    AfterUp = apply_ops_ext(UpOps, Db),
    AfterDown = apply_ops_ext(DownOps, AfterUp),
    ?assertEqual(Db, AfterDown).

%%====================================================================
%% field_to_column tests
%%====================================================================

field_to_column_test() ->
    Field = #kura_field{
        name = email, type = string, nullable = false, default = undefined, primary_key = false
    },
    Col = kura_schema_diff:field_to_column(Field),
    ?assertEqual(email, Col#kura_column.name),
    ?assertEqual(string, Col#kura_column.type),
    ?assertEqual(false, Col#kura_column.nullable),
    ?assertEqual(false, Col#kura_column.primary_key).

field_to_column_preserves_pk_test() ->
    Field = #kura_field{name = id, type = id, primary_key = true, nullable = false},
    Col = kura_schema_diff:field_to_column(Field),
    ?assertEqual(true, Col#kura_column.primary_key).

field_to_column_preserves_default_test() ->
    Field = #kura_field{name = active, type = boolean, default = true},
    Col = kura_schema_diff:field_to_column(Field),
    ?assertEqual(true, Col#kura_column.default).

field_to_column_preserves_nullable_test() ->
    Field = #kura_field{name = required, type = string, nullable = false},
    Col = kura_schema_diff:field_to_column(Field),
    ?assertEqual(false, Col#kura_column.nullable).

field_to_column_custom_column_name_test() ->
    Field = #kura_field{name = email, type = string, column = <<"email_address">>},
    Col = kura_schema_diff:field_to_column(Field),
    ?assertEqual(~"email_address", Col#kura_column.name),
    ?assertEqual(string, Col#kura_column.type).

field_to_column_undefined_column_uses_field_name_test() ->
    Field = #kura_field{name = email, type = string, column = undefined},
    Col = kura_schema_diff:field_to_column(Field),
    ?assertEqual(email, Col#kura_column.name).

field_to_column_all_types_test() ->
    Types = [
        id, integer, float, string, text, boolean, date, utc_datetime, uuid, jsonb, {array, string}
    ],
    lists:foreach(
        fun(T) ->
            Col = kura_schema_diff:field_to_column(#kura_field{name = x, type = T}),
            ?assertEqual(T, Col#kura_column.type)
        end,
        Types
    ).

%%====================================================================
%% belongs_to enrichment tests
%%====================================================================

build_desired_state_belongs_to_enrichment_test() ->
    stunt:new(bt_user, [non_strict]),
    stunt:new(bt_post, [non_strict]),
    stunt:expect(bt_user, table, fun() -> <<"users">> end),
    stunt:expect(bt_user, fields, fun() ->
        [#kura_field{name = id, type = id, primary_key = true}]
    end),
    stunt:expect(bt_post, table, fun() -> <<"posts">> end),
    stunt:expect(bt_post, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = user_id, type = integer}
        ]
    end),
    stunt:expect(bt_post, associations, fun() ->
        [#kura_assoc{name = user, type = belongs_to, schema = bt_user, foreign_key = user_id}]
    end),
    State = cols(kura_schema_diff:build_desired_state([bt_post])),
    [_, FkCol] = maps:get(<<"posts">>, State),
    ?assertEqual({<<"users">>, id}, FkCol#kura_column.references),
    ?assertEqual(no_action, FkCol#kura_column.on_delete),
    stunt:unload([bt_user, bt_post]).

build_desired_state_no_associations_callback_test() ->
    stunt:new(na_schema, [non_strict]),
    stunt:expect(na_schema, table, fun() -> <<"items">> end),
    stunt:expect(na_schema, fields, fun() ->
        [#kura_field{name = id, type = id, primary_key = true}]
    end),
    State = cols(kura_schema_diff:build_desired_state([na_schema])),
    [Col] = maps:get(<<"items">>, State),
    ?assertEqual(undefined, Col#kura_column.references),
    stunt:unload(na_schema).

build_desired_state_target_schema_unavailable_test() ->
    stunt:new(ts_post, [non_strict]),
    stunt:expect(ts_post, table, fun() -> <<"posts">> end),
    stunt:expect(ts_post, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = user_id, type = integer}
        ]
    end),
    stunt:expect(ts_post, associations, fun() ->
        [
            #kura_assoc{
                name = user, type = belongs_to, schema = nonexistent_schema, foreign_key = user_id
            }
        ]
    end),
    %% Skipping this used to emit a table with no foreign key at all, so the
    %% schema and the database disagreed with nothing on stdout to say so.
    ?assertError(
        {kura_schema_diff, {assoc_target_not_loadable, ts_post, user, nonexistent_schema, nofile}},
        kura_schema_diff:build_desired_state([ts_post])
    ),
    stunt:unload(ts_post).

%%====================================================================
%% Integration: build_db_state + build_desired_state + diff
%%====================================================================

full_roundtrip_new_schema_test() ->
    %% No migrations, one schema → create_table
    stunt:new(rt_schema, [non_strict]),
    stunt:expect(rt_schema, table, fun() -> <<"items">> end),
    stunt:expect(rt_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true, nullable = false},
            #kura_field{name = title, type = string, nullable = false}
        ]
    end),
    DbState = kura_schema_diff:build_db_state([]),
    DesiredState = kura_schema_diff:build_desired_state([rt_schema]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),
    ?assertMatch([{create_table, <<"items">>, [_, _]}], Up),
    ?assertMatch([{drop_table, <<"items">>}], Down),
    stunt:unload(rt_schema).

full_roundtrip_schema_matches_migrations_test() ->
    %% Schema matches existing migrations → no diff
    stunt:new(rt_mig, [non_strict]),
    stunt:new(rt_schema2, [non_strict]),
    stunt:expect(rt_mig, up, fun() ->
        [
            {create_table, <<"items">>, [
                #kura_column{name = id, type = id, primary_key = true, nullable = false},
                #kura_column{name = title, type = string, nullable = false}
            ]}
        ]
    end),
    stunt:expect(rt_schema2, table, fun() -> <<"items">> end),
    stunt:expect(rt_schema2, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true, nullable = false},
            #kura_field{name = title, type = string, nullable = false}
        ]
    end),
    DbState = kura_schema_diff:build_db_state([rt_mig]),
    DesiredState = kura_schema_diff:build_desired_state([rt_schema2]),
    ?assertEqual({[], []}, kura_schema_diff:diff(DbState, DesiredState)),
    stunt:unload([rt_mig, rt_schema2]).

full_roundtrip_add_field_test() ->
    %% Migration creates table, schema adds a field → alter_table add_column
    stunt:new(rt_mig2, [non_strict]),
    stunt:new(rt_schema3, [non_strict]),
    stunt:expect(rt_mig2, up, fun() ->
        [
            {create_table, <<"items">>, [
                #kura_column{name = id, type = id}
            ]}
        ]
    end),
    stunt:expect(rt_schema3, table, fun() -> <<"items">> end),
    stunt:expect(rt_schema3, fields, fun() ->
        [
            #kura_field{name = id, type = id},
            #kura_field{name = desc, type = text}
        ]
    end),
    DbState = kura_schema_diff:build_db_state([rt_mig2]),
    DesiredState = kura_schema_diff:build_desired_state([rt_schema3]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),
    ?assertMatch(
        [{alter_table, <<"items">>, [{add_column, #kura_column{name = desc, type = text}}]}], Up
    ),
    ?assertMatch([{alter_table, <<"items">>, [{drop_column, desc}]}], Down),
    stunt:unload([rt_mig2, rt_schema3]).

%%====================================================================
%% Index tests
%%====================================================================

build_db_state_tracks_indexes_test() ->
    stunt:new(m_idx2, [non_strict]),
    stunt:expect(m_idx2, up, fun() ->
        [
            {create_table, <<"users">>, [
                #kura_column{name = id, type = id},
                #kura_column{name = email, type = string}
            ]},
            {create_index, <<"users">>, [email], #{unique => true}}
        ]
    end),
    State = kura_schema_diff:build_db_state([m_idx2]),
    IdxState = idxs(State),
    ?assertEqual([{[email], #{unique => true}}], maps:get(<<"users">>, IdxState)),
    stunt:unload(m_idx2).

build_db_state_tracks_5tuple_indexes_test() ->
    stunt:new(m_idx5, [non_strict]),
    stunt:expect(m_idx5, up, fun() ->
        [
            {create_table, <<"t">>, [#kura_column{name = id, type = id}]},
            {create_index, <<"t_id_index">>, <<"t">>, [id], [unique]}
        ]
    end),
    State = kura_schema_diff:build_db_state([m_idx5]),
    IdxState = idxs(State),
    %% The explicit name is kept: drop_index names the index, not its columns.
    ?assertEqual([{[id], #{unique => true, name => ~"t_id_index"}}], maps:get(~"t", IdxState)),
    stunt:unload(m_idx5).

build_db_state_drop_index_test() ->
    stunt:new(m_idx_create, [non_strict]),
    stunt:new(m_idx_drop, [non_strict]),
    stunt:expect(m_idx_create, up, fun() ->
        [
            {create_table, <<"t">>, [#kura_column{name = id, type = id}]},
            {create_index, <<"t">>, [id], #{unique => true}}
        ]
    end),
    stunt:expect(m_idx_drop, up, fun() ->
        [{drop_index, <<"t_id_index">>}]
    end),
    State = kura_schema_diff:build_db_state([m_idx_create, m_idx_drop]),
    ?assertEqual([], maps:get(<<"t">>, idxs(State), [])),
    stunt:unload([m_idx_create, m_idx_drop]).

build_db_state_drop_column_drops_covering_indexes_test() ->
    %% Taure/kura#160: Postgres drops the index with the column, so replaying
    %% history must too, or the next compile emits a drop_index that 42704s.
    stunt:new(m_dci_create, [non_strict]),
    stunt:new(m_dci_drop, [non_strict]),
    stunt:expect(m_dci_create, up, fun() ->
        [
            {create_table, ~"t", [
                #kura_column{name = id, type = id},
                #kura_column{name = email, type = string},
                #kura_column{name = name, type = string}
            ]},
            {create_index, ~"t", [email], #{unique => true}},
            {create_index, ~"t_name_email_index", ~"t", [name, email], []},
            {create_index, ~"t", [name], #{}}
        ]
    end),
    stunt:expect(m_dci_drop, up, fun() ->
        [{alter_table, ~"t", [{drop_column, email}]}]
    end),
    State = kura_schema_diff:build_db_state([m_dci_create, m_dci_drop]),
    ?assertEqual([{[name], #{}}], maps:get(~"t", idxs(State))),
    stunt:unload([m_dci_create, m_dci_drop]).

build_desired_state_extracts_indexes_test() ->
    stunt:new(idx_schema, [non_strict]),
    stunt:expect(idx_schema, table, fun() -> <<"users">> end),
    stunt:expect(idx_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = email, type = string}
        ]
    end),
    stunt:expect(idx_schema, indexes, fun() ->
        [{[email], #{unique => true}}, {[id], #{}}]
    end),
    State = kura_schema_diff:build_desired_state([idx_schema]),
    IdxState = idxs(State),
    ?assertEqual([{[email], #{unique => true}}, {[id], #{}}], maps:get(<<"users">>, IdxState)),
    stunt:unload(idx_schema).

build_desired_state_no_indexes_callback_test() ->
    stunt:new(no_idx_schema, [non_strict]),
    stunt:expect(no_idx_schema, table, fun() -> <<"t">> end),
    stunt:expect(no_idx_schema, fields, fun() ->
        [#kura_field{name = id, type = id}]
    end),
    State = kura_schema_diff:build_desired_state([no_idx_schema]),
    ?assertEqual([], maps:get(<<"t">>, idxs(State))),
    stunt:unload(no_idx_schema).

diff_new_index_test() ->
    Db = #{columns => #{<<"t">> => [#kura_column{name = id, type = id}]}, indexes => #{}},
    Desired = #{
        columns => #{<<"t">> => [#kura_column{name = id, type = id}]},
        indexes => #{<<"t">> => [{[id], #{unique => true}}]}
    },
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertMatch([{create_index, <<"t">>, [id], #{unique := true}}], Up),
    ?assertMatch([{drop_index, <<"t_id_index">>}], Down).

diff_drop_index_test() ->
    Db = #{
        columns => #{<<"t">> => [#kura_column{name = id, type = id}]},
        indexes => #{<<"t">> => [{[id], #{unique => true}}]}
    },
    Desired = #{
        columns => #{<<"t">> => [#kura_column{name = id, type = id}]},
        indexes => #{<<"t">> => []}
    },
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertMatch([{drop_index, <<"t_id_index">>}], Up),
    ?assertMatch([{create_index, <<"t">>, [id], #{unique := true}}], Down).

diff_drop_column_drops_its_index_first_test() ->
    %% Taure/kura#160: after the column goes Postgres has already dropped
    %% the index (42704) and SQLite refuses the column drop, so the index
    %% has to go first, and come back only once the column is back.
    Db = #{
        columns => #{
            ~"t" => [#kura_column{name = id, type = id}, #kura_column{name = x, type = string}]
        },
        indexes => #{~"t" => [{[x], #{}}, {[id], #{unique => true}}]}
    },
    Desired = #{
        columns => #{~"t" => [#kura_column{name = id, type = id}]},
        indexes => #{~"t" => []}
    },
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertEqual(
        [
            {drop_index, ~"t_x_index"},
            {drop_index, ~"t_id_index"},
            {alter_table, ~"t", [{drop_column, x}]}
        ],
        Up
    ),
    ?assertMatch(
        [
            {alter_table, ~"t", [{add_column, #kura_column{name = x}}]},
            {create_index, ~"t", [id], _},
            {create_index, ~"t", [x], _}
        ],
        Down
    ).

diff_add_column_down_drops_its_index_first_test() ->
    Db = #{columns => #{~"t" => [#kura_column{name = id, type = id}]}, indexes => #{}},
    Desired = #{
        columns => #{
            ~"t" => [#kura_column{name = id, type = id}, #kura_column{name = x, type = string}]
        },
        indexes => #{~"t" => [{[x], #{}}]}
    },
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertMatch(
        [
            {alter_table, ~"t", [{add_column, #kura_column{name = x}}]},
            {create_index, ~"t", [x], _}
        ],
        Up
    ),
    ?assertEqual(
        [{drop_index, ~"t_x_index"}, {alter_table, ~"t", [{drop_column, x}]}], Down
    ).

diff_index_opts_change_drops_before_create_test() ->
    %% Same columns, so the same generated name: creating first fails 42P07.
    Cols = [#kura_column{name = id, type = id}, #kura_column{name = e, type = string}],
    Db = #{columns => #{~"t" => Cols}, indexes => #{~"t" => [{[e], #{}}]}},
    Desired = #{columns => #{~"t" => Cols}, indexes => #{~"t" => [{[e], #{unique => true}}]}},
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertEqual(
        [{drop_index, ~"t_e_index"}, {create_index, ~"t", [e], #{unique => true}}], Up
    ),
    ?assertEqual([{drop_index, ~"t_e_index"}, {create_index, ~"t", [e], #{}}], Down).

build_desired_state_index_on_unknown_column_aborts_test() ->
    stunt:new(idx_unknown_schema, [non_strict]),
    stunt:expect(idx_unknown_schema, table, fun() -> ~"t" end),
    stunt:expect(idx_unknown_schema, fields, fun() ->
        [#kura_field{name = id, type = id, primary_key = true}]
    end),
    stunt:expect(idx_unknown_schema, indexes, fun() -> [{[gone], #{}}] end),
    ?assertError(
        {kura_schema_diff, {index_unknown_column, idx_unknown_schema, gone}},
        kura_schema_diff:build_desired_state([idx_unknown_schema])
    ),
    stunt:unload(idx_unknown_schema).

diff_no_index_changes_test() ->
    Db = #{
        columns => #{<<"t">> => [#kura_column{name = id, type = id}]},
        indexes => #{<<"t">> => [{[id], #{unique => true}}]}
    },
    Desired = #{
        columns => #{<<"t">> => [#kura_column{name = id, type = id}]},
        indexes => #{<<"t">> => [{[id], #{unique => true}}]}
    },
    ?assertEqual({[], []}, kura_schema_diff:diff(Db, Desired)).

diff_new_table_with_indexes_test() ->
    stunt:new(new_idx_schema, [non_strict]),
    stunt:expect(new_idx_schema, table, fun() -> <<"users">> end),
    stunt:expect(new_idx_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = email, type = string}
        ]
    end),
    stunt:expect(new_idx_schema, indexes, fun() ->
        [{[email], #{unique => true}}]
    end),
    DbState = kura_schema_diff:build_db_state([]),
    DesiredState = kura_schema_diff:build_desired_state([new_idx_schema]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),
    ?assert(
        lists:any(
            fun
                ({create_table, <<"users">>, _}) -> true;
                (_) -> false
            end,
            Up
        )
    ),
    ?assert(
        lists:any(
            fun
                ({create_index, <<"users">>, [email], _}) -> true;
                (_) -> false
            end,
            Up
        )
    ),
    ?assert(
        lists:any(
            fun
                ({drop_table, <<"users">>}) -> true;
                (_) -> false
            end,
            Down
        )
    ),
    %% The drop_table above already drops the index, so emitting a
    %% drop_index after it makes the rollback fail with 42704.
    ?assertNot(
        lists:any(
            fun
                ({drop_index, _}) -> true;
                (_) -> false
            end,
            Down
        )
    ),
    stunt:unload(new_idx_schema).

diff_new_table_index_down_is_only_the_drop_table_test() ->
    %% Taure/rebar3_kura#43: two tables, each with two indexes, one of
    %% them unique and used as an ON CONFLICT target - the shape the
    %% first asobi extension generated, whose down/0 could not run.
    stunt:new(quests_schema, [non_strict]),
    stunt:expect(quests_schema, table, fun() -> <<"quests">> end),
    stunt:expect(quests_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = quest_key, type = string, nullable = false},
            #kura_field{name = counter, type = string, nullable = false},
            #kura_field{name = active, type = boolean, nullable = false}
        ]
    end),
    stunt:expect(quests_schema, indexes, fun() ->
        [{[quest_key], #{unique => true}}, {[counter, active], #{}}]
    end),
    stunt:new(progress_schema, [non_strict]),
    stunt:expect(progress_schema, table, fun() -> <<"quest_progress">> end),
    stunt:expect(progress_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = player_id, type = uuid, nullable = false},
            #kura_field{name = quest_id, type = uuid, nullable = false},
            #kura_field{name = period_key, type = string, nullable = false},
            #kura_field{name = completed_at, type = utc_datetime}
        ]
    end),
    stunt:expect(progress_schema, indexes, fun() ->
        [
            {[player_id, quest_id, period_key], #{unique => true}},
            {[player_id, completed_at], #{}}
        ]
    end),

    DbState = kura_schema_diff:build_db_state([]),
    DesiredState = kura_schema_diff:build_desired_state([quests_schema, progress_schema]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),

    %% Every declared index is still created.
    ?assertEqual(
        4,
        length([Op || {create_index, _, _, _} = Op <- Up])
    ),
    %% The down is the two table drops and nothing else.
    ?assertEqual(
        [{drop_table, <<"quests">>}, {drop_table, <<"quest_progress">>}],
        Down
    ),

    stunt:unload([quests_schema, progress_schema]).

%%====================================================================
%% Regression: schema declares an index that no migration creates
%%====================================================================
%%
%% Scenario from production (asobi): the schema's `indexes/0` declared
%% a unique index that's referenced by name in an `on_conflict` clause,
%% but the table-creating migration never emitted a `create_index` op.
%% `rebar3 kura compile` reported "schemas up to date" and downstream
%% upserts failed with `constraint "..." does not exist`.
%%
%% These tests pin the diff/3 contract for that case end-to-end:
%% - existing migration creates the table, no index op
%% - schema declares one or more indexes via `indexes/0`
%% - diff must emit `{create_index, ...}` ops (and matching downs)
%%
%% Coverage spans: single missing index, multiple missing indexes,
%% mixed existing+missing indexes, multi-column index, idempotency
%% after the generated migration is replayed.

diff_schema_declares_index_missing_from_migration_test() ->
    %% The classic asobi case: zone_snapshots table created without
    %% the unique index that the schema declares.
    stunt:new(m_create_zs, [non_strict]),
    stunt:expect(m_create_zs, up, fun() ->
        [
            {create_table, <<"zone_snapshots">>, [
                #kura_column{name = id, type = uuid, primary_key = true},
                #kura_column{name = world_id, type = uuid, nullable = false},
                #kura_column{name = zone_x, type = integer, nullable = false},
                #kura_column{name = zone_y, type = integer, nullable = false}
            ]}
        ]
    end),
    stunt:new(zs_schema, [non_strict]),
    stunt:expect(zs_schema, table, fun() -> <<"zone_snapshots">> end),
    stunt:expect(zs_schema, fields, fun() ->
        [
            #kura_field{name = id, type = uuid, primary_key = true},
            #kura_field{name = world_id, type = uuid, nullable = false},
            #kura_field{name = zone_x, type = integer, nullable = false},
            #kura_field{name = zone_y, type = integer, nullable = false}
        ]
    end),
    stunt:expect(zs_schema, indexes, fun() ->
        [{[world_id, zone_x, zone_y], #{unique => true}}]
    end),

    DbState = kura_schema_diff:build_db_state([m_create_zs]),
    DesiredState = kura_schema_diff:build_desired_state([zs_schema]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),

    %% No column-level diff: table is in sync.
    ?assert(
        not lists:any(
            fun
                ({create_table, _, _}) -> true;
                ({alter_table, _, _}) -> true;
                (_) -> false
            end,
            Up
        )
    ),
    %% Index missing from DB state must surface as a create_index op.
    ?assertMatch(
        [{create_index, <<"zone_snapshots">>, [world_id, zone_x, zone_y], #{unique := true}}],
        Up
    ),
    ?assertMatch(
        [{drop_index, <<"zone_snapshots_world_id_zone_x_zone_y_index">>}],
        Down
    ),

    stunt:unload([m_create_zs, zs_schema]).

diff_schema_declares_multiple_indexes_missing_test() ->
    %% Two declared indexes, neither in any migration. Both must
    %% appear in the up diff and both must have matching drops in the
    %% down diff.
    stunt:new(m_create_users, [non_strict]),
    stunt:expect(m_create_users, up, fun() ->
        [
            {create_table, <<"users">>, [
                #kura_column{name = id, type = id, primary_key = true},
                #kura_column{name = email, type = string, nullable = false},
                #kura_column{name = username, type = string, nullable = false}
            ]}
        ]
    end),
    stunt:new(users_schema, [non_strict]),
    stunt:expect(users_schema, table, fun() -> <<"users">> end),
    stunt:expect(users_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = email, type = string, nullable = false},
            #kura_field{name = username, type = string, nullable = false}
        ]
    end),
    stunt:expect(users_schema, indexes, fun() ->
        [
            {[email], #{unique => true}},
            {[username], #{unique => true}}
        ]
    end),

    DbState = kura_schema_diff:build_db_state([m_create_users]),
    DesiredState = kura_schema_diff:build_desired_state([users_schema]),
    {Up, _Down} = kura_schema_diff:diff(DbState, DesiredState),

    CreateIndexOps = [Op || {create_index, _, _, _} = Op <- Up],
    ?assertEqual(2, length(CreateIndexOps)),
    ?assert(
        lists:any(
            fun
                ({create_index, <<"users">>, [email], #{unique := true}}) -> true;
                (_) -> false
            end,
            CreateIndexOps
        )
    ),
    ?assert(
        lists:any(
            fun
                ({create_index, <<"users">>, [username], #{unique := true}}) -> true;
                (_) -> false
            end,
            CreateIndexOps
        )
    ),

    stunt:unload([m_create_users, users_schema]).

diff_schema_declares_mixed_existing_and_missing_indexes_test() ->
    %% One index already in migrations, one declared but missing. Only
    %% the missing one is emitted — the existing one must NOT be
    %% re-created (regression bait for the diff function double-counting).
    stunt:new(m_create_orders, [non_strict]),
    stunt:expect(m_create_orders, up, fun() ->
        [
            {create_table, <<"orders">>, [
                #kura_column{name = id, type = id, primary_key = true},
                #kura_column{name = customer_id, type = id, nullable = false},
                #kura_column{name = status, type = string, nullable = false}
            ]},
            {create_index, <<"orders">>, [customer_id], #{}}
        ]
    end),
    stunt:new(orders_schema, [non_strict]),
    stunt:expect(orders_schema, table, fun() -> <<"orders">> end),
    stunt:expect(orders_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = customer_id, type = id, nullable = false},
            #kura_field{name = status, type = string, nullable = false}
        ]
    end),
    stunt:expect(orders_schema, indexes, fun() ->
        [
            {[customer_id], #{}},
            {[status], #{}}
        ]
    end),

    DbState = kura_schema_diff:build_db_state([m_create_orders]),
    DesiredState = kura_schema_diff:build_desired_state([orders_schema]),
    {Up, _Down} = kura_schema_diff:diff(DbState, DesiredState),

    CreateIndexOps = [Op || {create_index, _, _, _} = Op <- Up],
    ?assertEqual(1, length(CreateIndexOps)),
    ?assertMatch([{create_index, <<"orders">>, [status], _}], CreateIndexOps),
    %% Make sure customer_id is NOT in the up diff
    ?assertNot(
        lists:any(
            fun
                ({create_index, <<"orders">>, [customer_id], _}) -> true;
                (_) -> false
            end,
            Up
        )
    ),

    stunt:unload([m_create_orders, orders_schema]).

diff_schema_idempotent_after_index_migration_replay_test() ->
    %% After the generator emits a create_index op and that op is
    %% replayed as a follow-up migration, the next diff must be empty.
    %% This is the idempotency property the user actually observes —
    %% if it fails the user sees `kura compile` re-emit the same
    %% migration on every run.
    stunt:new(m_create_pets, [non_strict]),
    stunt:expect(m_create_pets, up, fun() ->
        [
            {create_table, <<"pets">>, [
                #kura_column{name = id, type = id, primary_key = true},
                #kura_column{name = owner_id, type = id, nullable = false}
            ]}
        ]
    end),
    %% Simulate the migration the generator would emit.
    stunt:new(m_add_index_pets_owner, [non_strict]),
    stunt:expect(m_add_index_pets_owner, up, fun() ->
        [{create_index, <<"pets">>, [owner_id], #{}}]
    end),
    stunt:new(pets_schema, [non_strict]),
    stunt:expect(pets_schema, table, fun() -> <<"pets">> end),
    stunt:expect(pets_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = owner_id, type = id, nullable = false}
        ]
    end),
    stunt:expect(pets_schema, indexes, fun() ->
        [{[owner_id], #{}}]
    end),

    %% Before the index migration: diff emits create_index.
    DbBefore = kura_schema_diff:build_db_state([m_create_pets]),
    Desired = kura_schema_diff:build_desired_state([pets_schema]),
    {UpBefore, _DownBefore} = kura_schema_diff:diff(DbBefore, Desired),
    ?assertMatch([{create_index, <<"pets">>, [owner_id], _}], UpBefore),

    %% After the index migration is replayed: diff is empty.
    DbAfter = kura_schema_diff:build_db_state([m_create_pets, m_add_index_pets_owner]),
    ?assertEqual({[], []}, kura_schema_diff:diff(DbAfter, Desired)),

    stunt:unload([m_create_pets, m_add_index_pets_owner, pets_schema]).

diff_schema_index_column_order_is_preserved_test() ->
    %% B-tree indexes on (a, b) and (b, a) are different — they serve
    %% different query patterns and produce different generated names
    %% (`t_a_b_index` vs `t_b_a_index`). Earlier diff code sorted the
    %% column list before comparing, which silently coerced the emitted
    %% op to alphabetic order. The asobi case happened to work by
    %% coincidence (world_id, zone_x, zone_y already in alpha order),
    %% but a schema declaring `[zone_y, zone_x, world_id]` would have
    %% had its index renamed and broken the `on_conflict` clause that
    %% references the original constraint name.
    stunt:new(m_create_t, [non_strict]),
    stunt:expect(m_create_t, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = a, type = string},
                #kura_column{name = b, type = string}
            ]}
        ]
    end),
    stunt:new(t_schema_ba, [non_strict]),
    stunt:expect(t_schema_ba, table, fun() -> <<"t">> end),
    stunt:expect(t_schema_ba, fields, fun() ->
        [
            #kura_field{name = a, type = string},
            #kura_field{name = b, type = string}
        ]
    end),
    stunt:expect(t_schema_ba, indexes, fun() ->
        [{[b, a], #{}}]
    end),

    DbState = kura_schema_diff:build_db_state([m_create_t]),
    DesiredState = kura_schema_diff:build_desired_state([t_schema_ba]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),

    %% Column order must round-trip exactly as declared.
    ?assertMatch([{create_index, <<"t">>, [b, a], _}], Up),
    ?assertMatch([{drop_index, <<"t_b_a_index">>}], Down),

    stunt:unload([m_create_t, t_schema_ba]).

diff_schema_index_column_order_change_is_a_diff_test() ->
    %% Symmetric guarantee: if a migration created index `(a, b)` and
    %% the schema now declares `(b, a)`, the diff must emit BOTH a
    %% drop (of the old) and a create (of the new). A regression that
    %% silently treated those as equal would mask a real schema change.
    stunt:new(m_create_t2, [non_strict]),
    stunt:expect(m_create_t2, up, fun() ->
        [
            {create_table, <<"t">>, [
                #kura_column{name = a, type = string},
                #kura_column{name = b, type = string}
            ]},
            {create_index, <<"t">>, [a, b], #{}}
        ]
    end),
    stunt:new(t_schema_ba2, [non_strict]),
    stunt:expect(t_schema_ba2, table, fun() -> <<"t">> end),
    stunt:expect(t_schema_ba2, fields, fun() ->
        [
            #kura_field{name = a, type = string},
            #kura_field{name = b, type = string}
        ]
    end),
    stunt:expect(t_schema_ba2, indexes, fun() ->
        [{[b, a], #{}}]
    end),

    DbState = kura_schema_diff:build_db_state([m_create_t2]),
    DesiredState = kura_schema_diff:build_desired_state([t_schema_ba2]),
    {Up, _Down} = kura_schema_diff:diff(DbState, DesiredState),

    HasDrop = lists:any(
        fun
            ({drop_index, <<"t_a_b_index">>}) -> true;
            (_) -> false
        end,
        Up
    ),
    HasCreate = lists:any(
        fun
            ({create_index, <<"t">>, [b, a], _}) -> true;
            (_) -> false
        end,
        Up
    ),
    ?assert(HasDrop),
    ?assert(HasCreate),

    stunt:unload([m_create_t2, t_schema_ba2]).

diff_schema_index_with_multi_column_keys_test() ->
    %% Multi-column composite indexes round-trip through the diff.
    stunt:new(m_create_logs, [non_strict]),
    stunt:expect(m_create_logs, up, fun() ->
        [
            {create_table, <<"logs">>, [
                #kura_column{name = id, type = id, primary_key = true},
                #kura_column{name = tenant_id, type = id, nullable = false},
                #kura_column{name = created_at, type = utc_datetime, nullable = false}
            ]}
        ]
    end),
    stunt:new(logs_schema, [non_strict]),
    stunt:expect(logs_schema, table, fun() -> <<"logs">> end),
    stunt:expect(logs_schema, fields, fun() ->
        [
            #kura_field{name = id, type = id, primary_key = true},
            #kura_field{name = tenant_id, type = id, nullable = false},
            #kura_field{name = created_at, type = utc_datetime, nullable = false}
        ]
    end),
    stunt:expect(logs_schema, indexes, fun() ->
        [{[tenant_id, created_at], #{}}]
    end),

    DbState = kura_schema_diff:build_db_state([m_create_logs]),
    DesiredState = kura_schema_diff:build_desired_state([logs_schema]),
    {Up, Down} = kura_schema_diff:diff(DbState, DesiredState),

    ?assertMatch(
        [{create_index, <<"logs">>, [tenant_id, created_at], _}],
        Up
    ),
    %% Down emits drop_index using the conventional generated name.
    ?assertMatch(
        [{drop_index, <<"logs_tenant_id_created_at_index">>}],
        Down
    ),

    stunt:unload([m_create_logs, logs_schema]).

%%====================================================================
%% Helpers
%%====================================================================

%% Re-implement apply_ops externally for testing reversibility
apply_ops_ext([], State) ->
    State;
apply_ops_ext([{create_table, Name, Cols} | Rest], State) ->
    apply_ops_ext(Rest, State#{Name => Cols});
apply_ops_ext([{drop_table, Name} | Rest], State) ->
    apply_ops_ext(Rest, maps:remove(Name, State));
apply_ops_ext([{alter_table, Name, AlterOps} | Rest], State) ->
    Cols = maps:get(Name, State, []),
    NewCols = apply_alter_ops_ext(AlterOps, Cols),
    apply_ops_ext(Rest, State#{Name => NewCols}).

apply_alter_ops_ext([], Cols) ->
    Cols;
apply_alter_ops_ext([{add_column, Col} | Rest], Cols) ->
    apply_alter_ops_ext(Rest, Cols ++ [Col]);
apply_alter_ops_ext([{drop_column, Name} | Rest], Cols) ->
    apply_alter_ops_ext(Rest, [C || C <- Cols, C#kura_column.name =/= Name]);
apply_alter_ops_ext([{modify_column, Name, Type} | Rest], Cols) ->
    NewCols = [
        case C#kura_column.name of
            Name -> C#kura_column{type = Type};
            _ -> C
        end
     || C <- Cols
    ],
    apply_alter_ops_ext(Rest, NewCols).

%%====================================================================
%% Replay fidelity: history that matches the schema reports no drift
%%====================================================================

replay(Ops) ->
    Mod = list_to_atom("m_replay_" ++ integer_to_list(erlang:unique_integer([positive]))),
    stunt:new(Mod, [non_strict]),
    stunt:expect(Mod, up, fun() -> Ops end),
    try
        kura_schema_diff:build_db_state([Mod])
    after
        stunt:unload(Mod)
    end.

col(State, Table, Name) ->
    [Col] = [C || C <- maps:get(Table, cols(State)), C#kura_column.name =:= Name],
    Col.

users_and(Table, Cols) ->
    [
        {create_table, ~"users", [#kura_column{name = id, type = id, primary_key = true}]},
        {create_table, Table, [#kura_column{name = id, type = id, primary_key = true} | Cols]}
    ].

fk_desired(State, Table, Col, OnDelete) ->
    Cols = cols(State),
    Changed = [
        case C#kura_column.name of
            Col ->
                C#kura_column{
                    references = {~"users", id}, on_delete = OnDelete, on_update = undefined
                };
            _ ->
                C
        end
     || C <- maps:get(Table, Cols)
    ],
    #{columns => Cols#{Table => Changed}, indexes => idxs(State)}.

replay_hand_written_unquoted_fk_test() ->
    State = replay([
        {create_table, ~"users", [#kura_column{name = id, type = id, primary_key = true}]},
        {create_table, ~"user_tokens", [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = user_id, type = integer, nullable = false}
        ]},
        {execute,
            ~"ALTER TABLE user_tokens ADD CONSTRAINT user_tokens_user_id_fkey FOREIGN KEY (user_id) REFERENCES users(id) ON DELETE CASCADE"}
    ]),
    C = col(State, ~"user_tokens", user_id),
    ?assertEqual({~"users", id}, C#kura_column.references),
    ?assertEqual(cascade, C#kura_column.on_delete).

replay_lowercase_alter_column_test() ->
    State = replay([
        {create_table, ~"pets", [#kura_column{name = name, type = string}]},
        {execute, ~"alter table pets alter column name set not null;"}
    ]),
    ?assertEqual(false, (col(State, ~"pets", name))#kura_column.nullable).

replay_quoted_identifier_with_embedded_quote_test() ->
    State = replay([
        {create_table, ~"we\"ird", [#kura_column{name = c, type = string}]},
        {execute, ~"ALTER TABLE \"we\"\"ird\" ALTER COLUMN \"c\" SET DEFAULT 'x'"}
    ]),
    ?assertEqual(~"x", (col(State, ~"we\"ird", c))#kura_column.default).

diff_primary_key_is_not_null_either_way_test() ->
    %% A migration usually leaves nullable at its default on the key column;
    %% the schema often spells out nullable = false. Postgres has it NOT NULL.
    Db = #{~"t" => [#kura_column{name = id, type = id, primary_key = true}]},
    Desired = #{
        ~"t" => [#kura_column{name = id, type = id, primary_key = true, nullable = false}]
    },
    ?assertEqual({[], []}, kura_schema_diff:diff(Db, Desired)).

replay_drop_index_by_explicit_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"custom_name", ~"t", [a], []},
        {drop_index, ~"custom_name"}
    ]),
    ?assertEqual([], maps:get(~"t", idxs(State))).

diff_drops_a_named_index_by_its_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"custom_name", ~"t", [a], []}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => []}},
    {Up, _Down} = kura_schema_diff:diff(State, Desired),
    ?assertEqual([{drop_index, ~"custom_name"}], Up).

replay_rename_then_drop_column_drops_its_index_test() ->
    %% Taure/rebar3_kura#49
    State = replay([
        {create_table, ~"t", [#kura_column{name = old, type = string}]},
        {create_index, ~"t", [old], #{}},
        {alter_table, ~"t", [{rename_column, old, new}]},
        {alter_table, ~"t", [{drop_column, new}]}
    ]),
    ?assertEqual([], maps:get(~"t", idxs(State))).

diff_drops_a_renamed_columns_index_by_its_original_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = old, type = string}]},
        {create_index, ~"t", [old], #{}},
        {alter_table, ~"t", [{rename_column, old, new}]}
    ]),
    ?assertMatch([{[new], _}], maps:get(~"t", idxs(State))),
    Desired = #{columns => cols(State), indexes => #{~"t" => []}},
    {Up, _Down} = kura_schema_diff:diff(State, Desired),
    ?assertEqual([{drop_index, ~"t_old_index"}], Up).

replay_drop_column_named_in_a_partial_index_where_test() ->
    %% Taure/rebar3_kura#49
    State = replay([
        {create_table, ~"t", [
            #kura_column{name = a, type = string},
            #kura_column{name = deleted_at, type = utc_datetime},
            #kura_column{name = deleted_by, type = string}
        ]},
        {create_index, ~"t", [a], #{where => ~"deleted_at IS NULL"}},
        {create_index, ~"t_a_by", ~"t", [a], [{where, ~"deleted_by IS NULL"}]},
        {alter_table, ~"t", [{drop_column, deleted_at}]}
    ]),
    ?assertMatch([{[a], #{name := ~"t_a_by"}}], maps:get(~"t", idxs(State))).

pet_store_auth_history_matches_its_schemas_test() ->
    %% The history and schemas from Taure/kura#178: consistent, yet the
    %% differ asked to drop three live indexes, re-add an existing foreign
    %% key and SET NOT NULL on two primary keys.
    Db = replay([
        {execute, ~"CREATE EXTENSION IF NOT EXISTS citext"},
        {create_table, ~"users", [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = email, type = string, nullable = false}
        ]},
        {create_index, ~"users_email_index", ~"users", [email], [unique]},
        {create_table, ~"user_tokens", [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = user_id, type = integer, nullable = false},
            #kura_column{name = token, type = string, nullable = false},
            #kura_column{name = context, type = string, nullable = false}
        ]},
        {create_index, ~"user_tokens_user_id_index", ~"user_tokens", [user_id], []},
        {create_index, ~"user_tokens_context_token_index", ~"user_tokens", [context, token], [
            unique
        ]},
        {execute,
            ~"ALTER TABLE user_tokens ADD CONSTRAINT user_tokens_user_id_fkey FOREIGN KEY (user_id) REFERENCES users(id) ON DELETE CASCADE"}
    ]),
    Desired = #{
        columns => #{
            ~"users" => [
                #kura_column{name = id, type = id, primary_key = true, nullable = false},
                #kura_column{name = email, type = string, nullable = false}
            ],
            ~"user_tokens" => [
                #kura_column{name = id, type = id, primary_key = true, nullable = false},
                #kura_column{
                    name = user_id,
                    type = integer,
                    nullable = false,
                    references = {~"users", id},
                    on_delete = cascade
                },
                #kura_column{name = token, type = string, nullable = false},
                #kura_column{name = context, type = string, nullable = false}
            ]
        },
        indexes => #{
            ~"users" => [{[email], #{unique => true}}],
            ~"user_tokens" => [{[user_id], #{}}, {[context, token], #{unique => true}}]
        }
    },
    ?assertEqual({[], []}, kura_schema_diff:diff(Db, Desired)).

replay_lowercase_semicolon_fk_and_drop_test() ->
    Base =
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"  alter table k add constraint k_u_id_fkey foreign key (u_id) references users (id) on delete cascade;"}
            ],
    Added = col(replay(Base), ~"k", u_id),
    ?assertEqual({~"users", id}, Added#kura_column.references),
    ?assertEqual(cascade, Added#kura_column.on_delete),
    Dropped = col(
        replay(Base ++ [{execute, ~"alter table k drop constraint k_u_id_fkey;"}]), ~"k", u_id
    ),
    ?assertEqual(undefined, Dropped#kura_column.references).

replay_quoted_fk_identifiers_with_embedded_quotes_test() ->
    State = replay([
        {create_table, ~"us\"ers", [#kura_column{name = id, type = id, primary_key = true}]},
        {create_table, ~"k", [#kura_column{name = u_id, type = integer}]},
        {execute,
            ~"ALTER TABLE \"k\" ADD CONSTRAINT \"k\"\"fk\" FOREIGN KEY (\"u_id\") REFERENCES \"us\"\"ers\" (\"id\")"},
        {execute, ~"ALTER TABLE \"k\" DROP CONSTRAINT \"k\"\"fk\""}
    ]),
    ?assertEqual(undefined, (col(State, ~"k", u_id))#kura_column.references),
    Kept = replay([
        {create_table, ~"us\"ers", [#kura_column{name = id, type = id, primary_key = true}]},
        {create_table, ~"k", [#kura_column{name = u_id, type = integer}]},
        {execute,
            ~"ALTER TABLE \"k\" ADD CONSTRAINT \"k\"\"fk\" FOREIGN KEY (\"u_id\") REFERENCES \"us\"\"ers\" (\"id\")"}
    ]),
    ?assertEqual({~"us\"ers", id}, (col(Kept, ~"k", u_id))#kura_column.references).

replay_fk_on_update_is_recorded_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD CONSTRAINT k_u_id_fkey FOREIGN KEY (u_id) REFERENCES users(id) ON DELETE CASCADE ON UPDATE CASCADE"}
            ]
    ),
    C = col(State, ~"k", u_id),
    ?assertEqual({cascade, cascade}, {C#kura_column.on_delete, C#kura_column.on_update}),
    %% Regenerating the constraint would drop ON UPDATE, so changing it is refused.
    ?assertError(
        {kura_schema_diff, {fk_on_update_not_owned, ~"k", u_id, cascade}},
        kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, restrict))
    ).

replay_fk_tail_kura_cannot_express_is_left_alone_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD CONSTRAINT k_u_id_fkey FOREIGN KEY (u_id) REFERENCES users(id) ON DELETE CASCADE DEFERRABLE INITIALLY DEFERRED"}
            ]
    ),
    ?assertEqual({~"users", id}, (col(State, ~"k", u_id))#kura_column.references),
    ?assertEqual({[], []}, kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, cascade))),
    ?assertError(
        {kura_schema_diff, {fk_not_owned, ~"k", u_id}},
        kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, restrict))
    ),
    Elsewhere = fk_desired(State, ~"k", u_id, cascade),
    #{columns := #{~"k" := KCols} = DesCols} = Elsewhere,
    Moved = [
        case C#kura_column.name of
            u_id -> C#kura_column{references = {~"users", other}};
            _ -> C
        end
     || C <- KCols
    ],
    ?assertError(
        {kura_schema_diff, {fk_not_owned, ~"k", u_id}},
        kura_schema_diff:diff(State, Elsewhere#{columns => DesCols#{~"k" => Moved}})
    ).

diff_drops_a_custom_named_fk_by_its_name_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD CONSTRAINT fk_u FOREIGN KEY (u_id) REFERENCES users(id)"}
            ]
    ),
    {Up, Down} = kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, cascade)),
    ?assertMatch(
        [
            {execute, ~"ALTER TABLE \"k\" DROP CONSTRAINT \"fk_u\""},
            {execute, <<"ALTER TABLE \"k\" ADD CONSTRAINT \"fk_u\"", _/binary>>}
        ],
        Up
    ),
    ?assertMatch(
        [{execute, _}, {execute, <<"ALTER TABLE \"k\" ADD CONSTRAINT \"fk_u\"", _/binary>>}], Down
    ),
    Dropped = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD CONSTRAINT fk_u FOREIGN KEY (u_id) REFERENCES users(id)"},
                {execute, ~"ALTER TABLE k DROP CONSTRAINT fk_u"}
            ]
    ),
    ?assertEqual(undefined, (col(Dropped, ~"k", u_id))#kura_column.references).

replay_unnamed_fk_takes_the_postgres_name_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute, ~"ALTER TABLE k ADD FOREIGN KEY (u_id) REFERENCES users(id)"},
                {execute, ~"ALTER TABLE k DROP CONSTRAINT k_u_id_fkey"}
            ]
    ),
    ?assertEqual(undefined, (col(State, ~"k", u_id))#kura_column.references).

replay_renamed_fk_column_keeps_its_constraint_name_test() ->
    State = replay(
        users_and(~"k", [
            #kura_column{name = u_id, type = integer, references = {~"users", id}}
        ]) ++
            [
                {alter_table, ~"k", [{rename_column, u_id, owner_id}]}
            ]
    ),
    {Up, _} = kura_schema_diff:diff(State, fk_desired(State, ~"k", owner_id, cascade)),
    ?assertMatch([{execute, ~"ALTER TABLE \"k\" DROP CONSTRAINT \"k_u_id_fkey\""} | _], Up),
    Dropped = replay(
        users_and(~"k", [
            #kura_column{name = u_id, type = integer, references = {~"users", id}}
        ]) ++
            [
                {alter_table, ~"k", [{rename_column, u_id, owner_id}]},
                {execute, ~"ALTER TABLE k DROP CONSTRAINT k_u_id_fkey"}
            ]
    ),
    ?assertEqual(undefined, (col(Dropped, ~"k", owner_id))#kura_column.references).

replay_statement_split_across_lines_test() ->
    State = replay([
        {create_table, ~"orders", [#kura_column{name = note, type = string}]},
        {execute, ~"ALTER TABLE orders\n  ALTER COLUMN note\n  SET NOT NULL;\n"}
    ]),
    ?assertEqual(false, (col(State, ~"orders", note))#kura_column.nullable).

replay_bare_identifiers_fold_to_lower_case_test() ->
    State = replay([
        {create_table, ~"orders", [#kura_column{name = user_id, type = integer}]},
        {execute, ~"ALTER TABLE ORDERS ALTER USER_ID SET NOT NULL"}
    ]),
    ?assertEqual(false, (col(State, ~"orders", user_id))#kura_column.nullable).

replay_long_whitespace_still_matches_test() ->
    Padding = binary:copy(~" ", 5000),
    State = replay([
        {create_table, ~"orders", [#kura_column{name = note, type = string}]},
        {execute, <<"ALTER TABLE orders ALTER COLUMN note SET NOT NULL", Padding/binary, ";">>}
    ]),
    ?assertEqual(false, (col(State, ~"orders", note))#kura_column.nullable).

replay_default_round_trips_an_escaped_quote_test() ->
    Db = #{~"t" => [#kura_column{name = c, type = string}]},
    Desired = #{~"t" => [#kura_column{name = c, type = string, default = ~"it's"}]},
    {[], [], [{execute, SetDefault}], _} = diff_parts(Db, Desired),
    State = replay([
        {create_table, ~"t", [#kura_column{name = c, type = string}]}, {execute, SetDefault}
    ]),
    ?assertEqual(~"it's", (col(State, ~"t", c))#kura_column.default).

jsonb_default_literal_test() ->
    [
        begin
            Db = #{~"t" => [#kura_column{name = c, type = jsonb}]},
            Desired = #{~"t" => [#kura_column{name = c, type = jsonb, default = Default}]},
            {[], [], [{execute, Set}], [{execute, Drop}]} = diff_parts(Db, Desired),
            ?assertEqual(<<"ALTER TABLE \"t\" ALTER COLUMN \"c\" SET DEFAULT ", Sql/binary>>, Set),
            ?assertEqual(~"ALTER TABLE \"t\" ALTER COLUMN \"c\" DROP DEFAULT", Drop),
            {[], [], [{execute, Down}], _} = diff_parts(Desired, Db),
            ?assertEqual(~"ALTER TABLE \"t\" ALTER COLUMN \"c\" DROP DEFAULT", Down),
            {[], [], _, [{execute, Restore}]} = diff_parts(Desired, Db),
            ?assertEqual(Set, Restore)
        end
     || {Default, Sql} <- [
            {#{~"wildcard" => true}, ~"'{\"wildcard\":true}'::jsonb"},
            {#{~"note" => ~"it's"}, ~"'{\"note\":\"it''s\"}'::jsonb"},
            {[~"a", 1], ~"'[\"a\",1]'::jsonb"},
            {#{}, ~"'{}'::jsonb"},
            {[], ~"'[]'::jsonb"}
        ]
    ].

jsonb_default_round_trip_test() ->
    [
        begin
            Db = #{~"t" => [#kura_column{name = c, type = jsonb}]},
            Desired = #{~"t" => [#kura_column{name = c, type = jsonb, default = Default}]},
            {[], [], [{execute, SetDefault}], _} = diff_parts(Db, Desired),
            State = replay([
                {create_table, ~"t", [#kura_column{name = c, type = jsonb}]}, {execute, SetDefault}
            ]),
            ?assertEqual([], kura_schema_diff:unreplayed_executes(State)),
            ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired))
        end
     || Default <- [
            #{~"wildcard" => true},
            #{wildcard => true, nested => #{~"q" => ~"it's"}},
            [~"a", 1, null],
            #{}
        ]
    ].

atom_default_quoted_test() ->
    Db = #{~"t" => [#kura_column{name = c, type = string}]},
    Desired = #{~"t" => [#kura_column{name = c, type = string, default = 'it\'s'}]},
    {[], [], [{execute, Set}], _} = diff_parts(Db, Desired),
    ?assertEqual(~"ALTER TABLE \"t\" ALTER COLUMN \"c\" SET DEFAULT 'it''s'", Set),
    State = replay([{create_table, ~"t", [#kura_column{name = c, type = string}]}, {execute, Set}]),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)),
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired)).

non_json_defaults_differ_test() ->
    Db = #{~"t" => [#kura_column{name = c, type = jsonb, default = #{a => {1}}}]},
    Desired = #{~"t" => [#kura_column{name = c, type = jsonb, default = #{a => {2}}}]},
    ?assertError(
        {kura_schema_diff, {default_not_json, ~"t", ~"c"}}, kura_schema_diff:diff(Db, Desired)
    ),
    ?assertEqual(
        "table \"t\": the default of 'c' is a map or list that is not JSON, so it cannot be "
        "written as a jsonb literal",
        lists:flatten(kura_schema_diff:format_error({default_not_json, ~"t", ~"c"}))
    ).

jsonb_scalar_not_replayed_test() ->
    [
        begin
            SQL = <<"ALTER TABLE t ALTER COLUMN c SET DEFAULT ", Value/binary>>,
            State = replay([
                {create_table, ~"t", [#kura_column{name = c, type = jsonb}]}, {execute, SQL}
            ]),
            ?assertEqual(undefined, (col(State, ~"t", c))#kura_column.default),
            ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State))
        end
     || Value <- [~"'1'::jsonb", ~"'\"x\"'::jsonb", ~"'{bad'::jsonb", ~"'{}'::json"]
    ].

replay_default_expression_is_not_replayed_test() ->
    [
        begin
            SQL = <<"ALTER TABLE t ALTER COLUMN c SET DEFAULT ", Value/binary>>,
            State = replay([
                {create_table, ~"t", [#kura_column{name = c, type = string}]},
                {execute, SQL}
            ]),
            ?assertEqual(undefined, (col(State, ~"t", c))#kura_column.default),
            ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State))
        end
     || Value <- [~"'x'::text", ~"'", ~"now()", ~"nextval('s')", ~"1e5"]
    ].

replay_default_literals_ignore_case_test() ->
    [
        ?assertEqual(
            Expected,
            (col(
                replay([
                    {create_table, ~"t", [#kura_column{name = c, type = boolean}]},
                    {execute, <<"ALTER TABLE t ALTER COLUMN c SET DEFAULT ", Value/binary>>}
                ]),
                ~"t",
                c
            ))#kura_column.default
        )
     || {Value, Expected} <- [{~"TRUE", true}, {~"False", false}, {~"-3", -3}, {~"1.5", 1.5}]
    ].

replay_fk_action_after_an_unreadable_one_is_recorded_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD FOREIGN KEY (u_id) REFERENCES users(id) ON DELETE SET DEFAULT ON UPDATE CASCADE"}
            ]
    ),
    ?assertEqual(cascade, (col(State, ~"k", u_id))#kura_column.on_update).

replay_several_statements_are_not_replayed_test() ->
    SQL = ~"ALTER TABLE k ADD FOREIGN KEY (u_id) REFERENCES users(id); DROP TABLE k",
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++ [{execute, SQL}]
    ),
    ?assertEqual(undefined, (col(State, ~"k", u_id))#kura_column.references),
    ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State)).

replay_fk_on_delete_after_an_unknown_clause_is_recorded_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD FOREIGN KEY (u_id) REFERENCES users(id) DEFERRABLE ON DELETE CASCADE"}
            ]
    ),
    ?assertEqual(cascade, (col(State, ~"k", u_id))#kura_column.on_delete),
    ?assertEqual({[], []}, kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, cascade))).

replay_unknown_column_is_not_an_atom_leak_test() ->
    State = replay([
        {create_table, ~"orders", [#kura_column{name = note, type = string}]},
        {execute, ~"ALTER TABLE orders ALTER COLUMN never_an_atom_zq81 SET NOT NULL"}
    ]),
    ?assertError(badarg, binary_to_existing_atom(~"never_an_atom_zq81")),
    ?assertMatch([_], kura_schema_diff:unreplayed_executes(State)).

unreplayed_executes_name_a_known_table_test() ->
    State = replay([
        {execute, ~"CREATE EXTENSION IF NOT EXISTS citext"},
        {create_table, ~"users", [#kura_column{name = email, type = string}]},
        {execute, ~"CREATE INDEX CONCURRENTLY users_email_idx ON users (email)"},
        {execute,
            ~"CREATE FUNCTION touch() RETURNS trigger AS $$ BEGIN RETURN NEW; END $$ LANGUAGE plpgsql"}
    ]),
    ?assertEqual(
        [~"CREATE INDEX CONCURRENTLY users_email_idx ON users (email)"],
        kura_schema_diff:unreplayed_executes(State)
    ).

neutral_statements_skipped_test() ->
    Neutral = [
        ~"CREATE FUNCTION guard() RETURNS trigger AS $$ BEGIN IF NEW.a < 0 THEN RAISE EXCEPTION 'users; no'; END IF; RETURN NEW; END $$ LANGUAGE plpgsql",
        ~"CREATE OR REPLACE FUNCTION users_count() RETURNS bigint AS 'SELECT count(*) FROM users' LANGUAGE sql",
        ~"CREATE TRIGGER guard BEFORE INSERT ON users FOR EACH ROW EXECUTE FUNCTION guard()",
        ~"create or replace constraint trigger guard after update on users for each row execute function guard()",
        ~"-- why\nCREATE TRIGGER guard2 BEFORE UPDATE ON users FOR EACH ROW EXECUTE FUNCTION guard();",
        ~"CREATE PROCEDURE p() LANGUAGE sql AS $$ UPDATE users SET email = lower(email) $$",
        ~"DROP TRIGGER guard ON users",
        ~"DROP FUNCTION IF EXISTS guard()",
        ~"CREATE POLICY own ON users USING (email = current_user)",
        ~"ALTER POLICY own ON users USING (true)",
        ~"DROP POLICY own ON users",
        ~"GRANT SELECT, INSERT ON users TO app",
        ~"REVOKE UPDATE ON users FROM app",
        ~"COMMENT ON TABLE users IS 'drop this'",
        ~"ALTER TABLE users ENABLE ROW LEVEL SECURITY",
        ~"ALTER TABLE ONLY users NO FORCE ROW LEVEL SECURITY",
        ~"ALTER TABLE \"users\" DISABLE TRIGGER guard",
        ~"ALTER TABLE users ENABLE ALWAYS TRIGGER guard"
    ],
    State = replay(
        [{create_table, ~"users", [#kura_column{name = email, type = string}]}] ++
            [{execute, SQL} || SQL <- Neutral]
    ),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

body_cascade_test() ->
    InBody =
        ~"CREATE FUNCTION f() RETURNS trigger AS $$ BEGIN DROP TABLE users CASCADE; RETURN NEW; END $$ LANGUAGE plpgsql",
    InComment = ~"COMMENT ON TABLE users IS 'no CASCADE' -- CASCADE\n",
    Real = ~"DROP FUNCTION guard(users) CASCADE",
    State = replay([
        {create_table, ~"users", [#kura_column{name = email, type = string}]},
        {execute, InBody},
        {execute, InComment},
        {execute, Real}
    ]),
    ?assertEqual([Real], kura_schema_diff:unreplayed_executes(State)).

risky_statements_reported_test() ->
    Reported = [
        ~"DROP FUNCTION guard(users) CASCADE",
        ~"CREATE TRIGGER guard BEFORE INSERT ON users FOR EACH ROW EXECUTE FUNCTION guard(); ALTER TABLE users DROP COLUMN email",
        ~"CREATE FUNCTION f() RETURNS int AS $$ SELECT 1 $$ LANGUAGE sql; ALTER TABLE users DROP COLUMN email",
        ~"DO $$ BEGIN CREATE TRIGGER guard BEFORE INSERT ON users FOR EACH ROW EXECUTE FUNCTION guard(); END $$",
        ~"ALTER TABLE users DISABLE TRIGGER guard, DROP COLUMN email",
        ~"ALTER TABLE users ENABLE ROW LEVEL SECURITY, ADD COLUMN x int",
        ~"ALTER TABLE users ADD CONSTRAINT positive CHECK (length(email) > 0)",
        ~"CREATE INDEX users_email_idx ON users (email)"
    ],
    State = replay(
        [{create_table, ~"users", [#kura_column{name = email, type = string}]}] ++
            [{execute, SQL} || SQL <- Reported]
    ),
    ?assertEqual(Reported, kura_schema_diff:unreplayed_executes(State)).

unreplayed_executes_skip_dml_test() ->
    State = replay([
        {create_table, ~"users", [#kura_column{name = email, type = string}]},
        {execute, ~"UPDATE users SET email = lower(email)"},
        {execute, ~"INSERT INTO users (email) VALUES ('a@b')"},
        {execute, ~"DELETE FROM users WHERE email IS NULL"}
    ]),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

replay_rename_rewrites_a_partial_index_where_test() ->
    Base = [
        {create_table, ~"t", [
            #kura_column{name = user_id, type = integer},
            #kura_column{name = old, type = utc_datetime}
        ]},
        {create_index, ~"t", [user_id], #{where => ~"old IS NULL"}},
        {alter_table, ~"t", [{rename_column, old, new}]}
    ],
    ?assertMatch([{[user_id], #{where := ~"new IS NULL"}}], maps:get(~"t", idxs(replay(Base)))),
    Dropped = replay(Base ++ [{alter_table, ~"t", [{drop_column, new}]}]),
    ?assertEqual([], maps:get(~"t", idxs(Dropped))).

replay_rename_to_a_column_with_replacement_characters_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = old, type = utc_datetime}]},
        {create_index, ~"t", [old], #{where => ~"old IS NULL"}},
        {alter_table, ~"t", [{rename_column, old, 'a&b\\1'}]}
    ]),
    ?assertMatch([{_, #{where := ~"a&b\\1 IS NULL"}}], maps:get(~"t", idxs(State))).

diff_after_a_rename_matches_the_schema_by_structure_test() ->
    %% kura_schema_verify matches indexes by columns, uniqueness and WHERE,
    %% so the index keeping its pre-rename name is not drift either.
    State = replay([
        {create_table, ~"t", [#kura_column{name = old, type = string}]},
        {create_index, ~"t", [old], #{}},
        {alter_table, ~"t", [{rename_column, old, new}]}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => [{[new], #{}}]}},
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired)).

diff_rollback_recreates_a_named_index_under_its_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"custom", ~"t", [a], [unique, {where, ~"a IS NOT NULL"}]}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => []}},
    ?assertEqual(
        {[{drop_index, ~"custom"}], [
            {create_index, ~"custom", ~"t", [a], [unique, {where, ~"a IS NOT NULL"}]}
        ]},
        kura_schema_diff:diff(State, Desired)
    ).

diff_drops_one_of_two_equivalent_indexes_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"t", [a], #{}},
        {create_index, ~"custom", ~"t", [a], []}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => [{[a], #{}}]}},
    {Up, Down} = kura_schema_diff:diff(State, Desired),
    ?assertEqual(1, length(Up)),
    ?assertEqual(1, length(Down)).

index_where_match_treats_the_column_name_literally_test() ->
    State = replay([
        {create_table, ~"t", [
            #kura_column{name = a, type = string},
            #kura_column{name = 'x.y', type = string}
        ]},
        {create_index, ~"t", [a], #{where => ~"xzy IS NULL"}},
        {alter_table, ~"t", [{drop_column, 'x.y'}]}
    ]),
    ?assertMatch([{[a], _}], maps:get(~"t", idxs(State))).

diff_refuses_rather_than_drop_not_null_from_a_demoted_primary_key_test() ->
    Db = #{~"t" => [#kura_column{name = id, type = id, primary_key = true}]},
    Desired = #{~"t" => [#kura_column{name = id, type = id}]},
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", id, false, ~"t_pkey"}},
        kura_schema_diff:diff(Db, Desired)
    ).

diff_parts(Db, Desired) ->
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    {
        [Op || {alter_table, _, _} = Op <- Up],
        [Op || {alter_table, _, _} = Op <- Down],
        [Op || {execute, _} = Op <- Up],
        [Op || {execute, _} = Op <- Down]
    }.

replay_default_with_a_semicolon_round_trips_test() ->
    Db = #{~"t" => [#kura_column{name = c, type = string}]},
    Desired = #{~"t" => [#kura_column{name = c, type = string, default = ~"a;b"}]},
    {[], [], [{execute, SetDefault}], _} = diff_parts(Db, Desired),
    State = replay([
        {create_table, ~"t", [#kura_column{name = c, type = string}]}, {execute, SetDefault}
    ]),
    ?assertEqual(~"a;b", (col(State, ~"t", c))#kura_column.default),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

replay_latin1_seed_data_does_not_crash_test() ->
    State = replay([
        {create_table, ~"cities", [#kura_column{name = name, type = string}]},
        {execute, <<"INSERT INTO cities (name) VALUES ('Malm", 246, "')">>},
        {execute, <<"ALTER TABLE cities ALTER COLUMN name SET DEFAULT 'Malm", 246, "'">>}
    ]),
    ?assertEqual(<<"Malm", 246>>, (col(State, ~"cities", name))#kura_column.default).

replay_latin1_ddl_is_reported_test() ->
    SQL = <<"ALTER TABLE cities ADD CHECK (name <> 'Malm", 246, "')">>,
    State = replay([
        {create_table, ~"cities", [#kura_column{name = name, type = string}]}, {execute, SQL}
    ]),
    ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State)).

replay_ddl_anywhere_in_an_execute_is_reported_test() ->
    [
        begin
            State = replay([
                {create_table, ~"t", [#kura_column{name = c, type = string}]}, {execute, SQL}
            ]),
            ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State))
        end
     || SQL <- [
            ~"UPDATE t SET c = 'x'; ALTER TABLE t ALTER COLUMN c SET NOT NULL",
            ~"DO $$ BEGIN ALTER TABLE t ALTER COLUMN c SET NOT NULL; END $$",
            ~"-- note\nALTER TABLE t ADD CHECK (c <> '')"
        ]
    ].

replay_ddl_words_inside_literals_are_not_ddl_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = c, type = string}]},
        {execute, ~"UPDATE t SET c = 'drop table t'"}
    ]),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

replay_statement_that_changes_nothing_is_reported_test() ->
    [
        begin
            State = replay([
                {create_table, ~"t", [#kura_column{name = c, type = string}]}, {execute, SQL}
            ]),
            ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State))
        end
     || SQL <- [
            ~"ALTER TABLE t DROP CONSTRAINT t_c_check",
            ~"ALTER TABLE t ALTER COLUMN name SET NOT NULL",
            ~"ALTER TABLE t ADD FOREIGN KEY (name) REFERENCES users(id)"
        ]
    ].

replay_default_null_drops_the_default_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = c, type = string, default = ~"x"}]},
        {execute, ~"ALTER TABLE t ALTER COLUMN c SET DEFAULT NULL"}
    ]),
    ?assertEqual(undefined, (col(State, ~"t", c))#kura_column.default),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

replay_default_exponent_is_not_replayed_test() ->
    [
        begin
            SQL = <<"ALTER TABLE t ALTER COLUMN c SET DEFAULT ", Value/binary>>,
            State = replay([
                {create_table, ~"t", [#kura_column{name = c, type = float}]}, {execute, SQL}
            ]),
            ?assertEqual(undefined, (col(State, ~"t", c))#kura_column.default),
            ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State))
        end
     || Value <- [~"1e5", ~"1.5e3"]
    ].

replay_reports_a_table_whose_name_holds_regex_syntax_test() ->
    SQL = ~"ALTER TABLE \"a\\Eb(\" ADD CHECK (c <> '')",
    State = replay([
        {create_table, ~"a\\Eb(", [#kura_column{name = c, type = string}]}, {execute, SQL}
    ]),
    ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State)).

replay_rename_keeps_a_hand_written_fk_unowned_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute, ~"ALTER TABLE k ADD FOREIGN KEY (u_id) REFERENCES users(id) DEFERRABLE"},
                {alter_table, ~"k", [{rename_column, u_id, owner_id}]}
            ]
    ),
    ?assertError(
        {kura_schema_diff, {fk_not_owned, ~"k", owner_id}},
        kura_schema_diff:diff(State, fk_desired(State, ~"k", owner_id, cascade))
    ).

replay_recreated_table_forgets_the_old_fk_meta_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD CONSTRAINT fk_u FOREIGN KEY (u_id) REFERENCES users(id) DEFERRABLE"},
                {drop_table, ~"k"},
                {create_table, ~"k", [
                    #kura_column{name = u_id, type = integer, references = {~"users", id}}
                ]}
            ]
    ),
    {Up, _} = kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, cascade)),
    ?assertMatch([{execute, ~"ALTER TABLE \"k\" DROP CONSTRAINT \"k_u_id_fkey\""} | _], Up).

replay_readded_column_forgets_the_old_fk_meta_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD CONSTRAINT fk_u FOREIGN KEY (u_id) REFERENCES users(id) DEFERRABLE"},
                {alter_table, ~"k", [{drop_column, u_id}]},
                {alter_table, ~"k", [
                    {add_column, #kura_column{
                        name = u_id, type = integer, references = {~"users", id}
                    }}
                ]}
            ]
    ),
    {Up, _} = kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, cascade)),
    ?assertMatch([{execute, ~"ALTER TABLE \"k\" DROP CONSTRAINT \"k_u_id_fkey\""} | _], Up).

replay_repeated_on_delete_is_hand_written_test() ->
    State = replay(
        users_and(~"k", [#kura_column{name = u_id, type = integer}]) ++
            [
                {execute,
                    ~"ALTER TABLE k ADD FOREIGN KEY (u_id) REFERENCES users(id) ON DELETE CASCADE ON DELETE RESTRICT"}
            ]
    ),
    ?assertError(
        {kura_schema_diff, {fk_not_owned, ~"k", u_id}},
        kura_schema_diff:diff(State, fk_desired(State, ~"k", u_id, restrict))
    ).

diff_drops_the_index_whose_options_differ_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"t_a_unique", ~"t", [a], [unique]},
        {create_index, ~"t_a_plain", ~"t", [a], []}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => [{[a], #{unique => true}}]}},
    ?assertEqual(
        {[{drop_index, ~"t_a_plain"}], [{create_index, ~"t_a_plain", ~"t", [a], []}]},
        kura_schema_diff:diff(State, Desired)
    ).

diff_recreates_an_unnamed_index_under_its_generated_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"t", [a], #{unique => true}}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => []}},
    ?assertEqual(
        {[{drop_index, ~"t_a_index"}], [{create_index, ~"t", [a], #{unique => true}}]},
        kura_schema_diff:diff(State, Desired)
    ).

diff_recreates_an_index_named_as_generated_without_its_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = string}]},
        {create_index, ~"t_a_index", ~"t", [a], [unique]}
    ]),
    Desired = #{columns => cols(State), indexes => #{~"t" => []}},
    ?assertEqual(
        {[{drop_index, ~"t_a_index"}], [{create_index, ~"t", [a], #{unique => true}}]},
        kura_schema_diff:diff(State, Desired)
    ).

%%====================================================================
%% down/0 undoes up/0 in reverse (Taure/rebar3_kura#41)
%%====================================================================

new_authors_table() ->
    [#kura_column{name = id, type = id, primary_key = true}].

diff_down_drops_a_new_reference_column_before_its_table_test() ->
    Db = #{~"posts" => [#kura_column{name = id, type = id, primary_key = true}]},
    AuthorId = #kura_column{name = author_id, type = integer, references = {~"authors", id}},
    Desired = #{
        ~"authors" => new_authors_table(),
        ~"posts" => [#kura_column{name = id, type = id, primary_key = true}, AuthorId]
    },
    {Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertEqual(
        [
            {create_table, ~"authors", new_authors_table()},
            {alter_table, ~"posts", [{add_column, AuthorId}]}
        ],
        Up
    ),
    ?assertEqual(
        [{alter_table, ~"posts", [{drop_column, author_id}]}, {drop_table, ~"authors"}],
        Down
    ).

diff_down_drops_a_new_foreign_key_before_its_table_test() ->
    Db = #{
        ~"posts" => [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = author_id, type = integer}
        ]
    },
    Desired = #{
        ~"authors" => new_authors_table(),
        ~"posts" => [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = author_id, type = integer, references = {~"authors", id}}
        ]
    },
    {_Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertEqual(
        [
            {execute, ~"ALTER TABLE \"posts\" DROP CONSTRAINT \"posts_author_id_fkey\""},
            {drop_table, ~"authors"}
        ],
        Down
    ).

diff_down_drops_a_referencing_new_table_first_test() ->
    Desired = #{
        ~"authors" => new_authors_table(),
        ~"books" => [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = author_id, type = integer, references = {~"authors", id}}
        ],
        ~"zines" => [#kura_column{name = id, type = id, primary_key = true}]
    },
    {_Up, Down} = kura_schema_diff:diff(#{}, Desired),
    ?assertEqual(
        [{drop_table, ~"books"}, {drop_table, ~"zines"}, {drop_table, ~"authors"}],
        Down
    ).

diff_down_drops_a_self_referencing_new_table_test() ->
    Desired = #{
        ~"nodes" => [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = parent_id, type = integer, references = {~"nodes", id}}
        ]
    },
    ?assertMatch({_, [{drop_table, ~"nodes"}]}, kura_schema_diff:diff(#{}, Desired)).

diff_up_creates_a_referenced_new_table_first_test() ->
    Posts = [#kura_column{name = user_id, type = integer, references = {~"users", id}}],
    Desired = #{~"posts" => Posts, ~"users" => new_authors_table()},
    ?assertEqual(
        {
            [{create_table, ~"users", new_authors_table()}, {create_table, ~"posts", Posts}],
            [{drop_table, ~"posts"}, {drop_table, ~"users"}]
        },
        kura_schema_diff:diff(#{}, Desired)
    ).

diff_refuses_new_tables_that_reference_each_other_test() ->
    Desired = #{
        ~"a" => [#kura_column{name = b_id, type = integer, references = {~"b", id}}],
        ~"b" => [#kura_column{name = a_id, type = integer, references = {~"a", id}}],
        ~"c" => [#kura_column{name = a_id, type = integer, references = {~"a", id}}],
        ~"d" => new_authors_table()
    },
    ?assertError(
        {kura_schema_diff, {reference_cycle, [~"a", ~"b"]}}, kura_schema_diff:diff(#{}, Desired)
    ).

format_error_reference_cycle_test() ->
    Msg = lists:flatten(kura_schema_diff:format_error({reference_cycle, [~"a", ~"b"]})),
    ?assertNotEqual(nomatch, string:find(Msg, "\"a\", \"b\"")),
    ?assertNotEqual(nomatch, string:find(Msg, "hand-written migration")).

%%====================================================================
%% Replay of create_table/4 (Taure/rebar3_kura#52)
%%====================================================================

replay_create_table_with_constraints_test() ->
    State = replay([
        {create_table, ~"t",
            [#kura_column{name = id, type = id}, #kura_column{name = a, type = string}], [
                {primary_key, [id]}
            ]}
    ]),
    Desired = #{
        ~"t" => [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = a, type = string}
        ]
    },
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired)),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

replay_create_table_composite_primary_key_test() ->
    State = replay([
        {create_table, ~"t",
            [
                #kura_column{name = a, type = integer},
                #kura_column{name = b, type = integer},
                #kura_column{name = c, type = string}
            ],
            [{primary_key, [a, b]}]}
    ]),
    ?assertEqual(
        [true, true, false],
        [C#kura_column.primary_key || C <- maps:get(~"t", cols(State))]
    ).

replay_create_table_notes_constraints_it_cannot_model_test() ->
    State = replay([
        {create_table, ~"t",
            [#kura_column{name = a, type = string}, #kura_column{name = b, type = integer}], [
                {unique, [a, b]}, {check, ~"b > 0"}, {unique, [b]}
            ]}
    ]),
    ?assertEqual(
        [~"CREATE TABLE \"t\" (... UNIQUE (\"a\", \"b\"), UNIQUE (\"b\"))"],
        kura_schema_diff:unreplayed_executes(State)
    ),
    ?assertEqual([a, b], [C#kura_column.name || C <- maps:get(~"t", cols(State))]).

replay_create_table_without_constraints_test() ->
    State = replay([{create_table, ~"t", [#kura_column{name = a, type = string}], []}]),
    ?assertEqual(#{~"t" => [#kura_column{name = a, type = string}]}, cols(State)),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

%%====================================================================
%% Primary key changes are refused (Taure/rebar3_kura#53)
%%====================================================================

keyed_on(Key) ->
    [
        #kura_column{name = id, type = id, primary_key = Key =:= id, nullable = false},
        #kura_column{name = uuid, type = uuid, primary_key = Key =:= uuid, nullable = false}
    ].

diff_refuses_a_column_leaving_the_primary_key_test() ->
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", id, false, ~"t_pkey"}},
        kura_schema_diff:diff(#{~"t" => keyed_on(id)}, #{~"t" => keyed_on(none)})
    ).

diff_refuses_a_column_joining_the_primary_key_test() ->
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", uuid, true, ~"t_pkey"}},
        kura_schema_diff:diff(#{~"t" => keyed_on(none)}, #{~"t" => keyed_on(uuid)})
    ).

diff_refuses_a_moved_primary_key_test() ->
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", id, false, ~"t_pkey"}},
        kura_schema_diff:diff(#{~"t" => keyed_on(id)}, #{~"t" => keyed_on(uuid)})
    ).

format_error_primary_key_changed_test() ->
    Joined = lists:flatten(
        kura_schema_diff:format_error({primary_key_changed, ~"t", uuid, true, ~"t_key"})
    ),
    ?assertNotEqual(nomatch, string:find(Joined, "table \"t\"")),
    ?assertNotEqual(nomatch, string:find(Joined, "adds column 'uuid' to the primary key")),
    ?assertNotEqual(nomatch, string:find(Joined, "hand-written migration")),
    ?assertNotEqual(nomatch, string:find(Joined, "DROP CONSTRAINT \\\"t_key\\\"")),
    ?assertNotEqual(nomatch, string:find(Joined, "SQLite")),
    Left = lists:flatten(
        kura_schema_diff:format_error({primary_key_changed, ~"t", id, false, ~"t_pkey"})
    ),
    ?assertNotEqual(nomatch, string:find(Left, "takes column 'id' out of the primary key")).

diff_refuses_a_new_key_column_on_an_existing_table_test() ->
    Db = #{~"t" => [#kura_column{name = a, type = string}]},
    Desired = #{
        ~"t" => [
            #kura_column{name = a, type = string},
            #kura_column{name = id, type = id, primary_key = true}
        ]
    },
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", id, true, ~"t_pkey"}},
        kura_schema_diff:diff(Db, Desired)
    ).

diff_refuses_dropping_a_key_column_test() ->
    Db = #{~"t" => keyed_on(id)},
    Desired = #{~"t" => [#kura_column{name = uuid, type = uuid, nullable = false}]},
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", id, false, ~"t_pkey"}},
        kura_schema_diff:diff(Db, Desired)
    ).

diff_refusal_names_a_recorded_key_constraint_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = id, type = id, nullable = false}]},
        {execute, ~"ALTER TABLE t ADD CONSTRAINT t_key PRIMARY KEY (id)"}
    ]),
    ?assertError(
        {kura_schema_diff, {primary_key_changed, ~"t", id, false, ~"t_key"}},
        kura_schema_diff:diff(State, #{~"t" => [#kura_column{name = id, type = id}]})
    ).

diff_refusal_names_the_truncated_key_constraint_test() ->
    Long = binary:copy(~"a", 60),
    Db = #{Long => [#kura_column{name = id, type = id, primary_key = true}]},
    Expected = <<(binary:copy(~"a", 58))/binary, "_pkey">>,
    ?assertError(
        {kura_schema_diff, {primary_key_changed, Long, id, false, Expected}},
        kura_schema_diff:diff(Db, #{Long => [#kura_column{name = id, type = id}]})
    ).

replay_drops_a_key_under_its_truncated_name_test() ->
    Table = <<(binary:copy(~"a", 57))/binary, "é"/utf8, "b">>,
    Constraint = <<(binary:copy(~"a", 57))/binary, "_pkey">>,
    State = replay([
        {create_table, Table, [#kura_column{name = id, type = id, primary_key = true}]},
        {execute,
            <<"ALTER TABLE \"", Table/binary, "\" DROP CONSTRAINT \"", Constraint/binary, "\"">>}
    ]),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)),
    ?assertEqual(false, (col(State, Table, id))#kura_column.primary_key).

replay_table_rebuild_changes_the_key_on_any_backend_test() ->
    Cols = [#kura_column{name = a, type = integer}, #kura_column{name = b, type = integer}],
    State = replay([
        {create_table, ~"t", [#kura_column{name = id, type = id, primary_key = true} | Cols]},
        {create_table, ~"t_rebuild", Cols, [{primary_key, [a, b]}]},
        {execute, ~"INSERT INTO t_rebuild (a, b) SELECT a, b FROM t"},
        {drop_table, ~"t"},
        {create_table, ~"t", Cols, [{primary_key, [a, b]}]},
        {execute, ~"INSERT INTO t (a, b) SELECT a, b FROM t_rebuild"},
        {drop_table, ~"t_rebuild"}
    ]),
    Desired = #{
        ~"t" => [
            #kura_column{name = a, type = integer, primary_key = true},
            #kura_column{name = b, type = integer, primary_key = true}
        ]
    },
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)),
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired)).

replay_hand_written_primary_key_move_test() ->
    State = replay([
        {create_table, ~"t", [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = uuid, type = uuid, nullable = false}
        ]},
        {execute, ~"ALTER TABLE t DROP CONSTRAINT t_pkey"},
        {execute, ~"ALTER TABLE \"t\" ADD PRIMARY KEY (\"uuid\")"}
    ]),
    ?assertEqual({[], []}, kura_schema_diff:diff(State, #{~"t" => keyed_on(uuid)})),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

replay_dropped_primary_key_leaves_not_null_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = id, type = id, primary_key = true}]},
        {execute, ~"ALTER TABLE t DROP CONSTRAINT t_pkey"}
    ]),
    ?assertEqual(
        [#kura_column{name = id, type = id, primary_key = false, nullable = false}],
        maps:get(~"t", cols(State))
    ).

replay_named_composite_primary_key_test() ->
    State = replay([
        {create_table, ~"t", [
            #kura_column{name = a, type = integer},
            #kura_column{name = b, type = integer},
            #kura_column{name = c, type = integer}
        ]},
        {execute, ~"alter table t add constraint t_ab primary key (a, b);"}
    ]),
    ?assertEqual(
        [true, true, false],
        [C#kura_column.primary_key || C <- maps:get(~"t", cols(State))]
    ),
    Dropped = replay([
        {create_table, ~"t", [#kura_column{name = a, type = integer}]},
        {execute, ~"ALTER TABLE t ADD CONSTRAINT t_a PRIMARY KEY (a)"},
        {execute, ~"ALTER TABLE t DROP CONSTRAINT t_pkey"},
        {execute, ~"ALTER TABLE t DROP CONSTRAINT t_a"}
    ]),
    ?assertEqual(
        [#kura_column{name = a, type = integer, nullable = false}],
        maps:get(~"t", cols(Dropped))
    ),
    ?assertEqual(
        [~"ALTER TABLE t DROP CONSTRAINT t_pkey"], kura_schema_diff:unreplayed_executes(Dropped)
    ).

replay_primary_key_on_an_unknown_column_is_noted_test() ->
    Bad = [
        ~"ALTER TABLE t ADD PRIMARY KEY (nope_not_a_column)",
        ~"ALTER TABLE t ADD PRIMARY KEY (a, )",
        ~"ALTER TABLE t ADD PRIMARY KEY USING INDEX t_a_index"
    ],
    lists:foreach(
        fun(SQL) ->
            State = replay([
                {create_table, ~"t", [#kura_column{name = a, type = integer}]},
                {execute, SQL}
            ]),
            ?assertEqual([SQL], kura_schema_diff:unreplayed_executes(State)),
            ?assertEqual(
                [#kura_column{name = a, type = integer}], maps:get(~"t", cols(State))
            )
        end,
        Bad
    ).

replay_drop_table_forgets_a_custom_primary_key_name_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = a, type = integer}]},
        {execute, ~"ALTER TABLE t ADD CONSTRAINT t_a PRIMARY KEY (a)"},
        {drop_table, ~"t"},
        {create_table, ~"t", [#kura_column{name = a, type = integer, primary_key = true}]},
        {execute, ~"ALTER TABLE t DROP CONSTRAINT t_pkey"}
    ]),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

%%====================================================================
%% Renaming a referenced column (Taure/rebar3_kura#54)
%%====================================================================

replay_rename_of_a_referenced_column_retargets_references_test() ->
    State = replay([
        {create_table, ~"users", [#kura_column{name = id, type = id, primary_key = true}]},
        {create_table, ~"posts", [
            #kura_column{name = user_id, type = integer, references = {~"users", id}}
        ]},
        {alter_table, ~"users", [{rename_column, id, user_id}]}
    ]),
    Desired = #{
        ~"users" => [#kura_column{name = user_id, type = id, primary_key = true}],
        ~"posts" => [
            #kura_column{name = user_id, type = integer, references = {~"users", user_id}}
        ]
    },
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired)).

replay_rename_retargets_a_self_reference_test() ->
    State = replay([
        {create_table, ~"nodes", [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = parent_id, type = integer, references = {~"nodes", id}}
        ]},
        {alter_table, ~"nodes", [{rename_column, id, node_id}]}
    ]),
    ?assertEqual({~"nodes", node_id}, (col(State, ~"nodes", parent_id))#kura_column.references).

replay_rename_leaves_other_references_alone_test() ->
    State = replay([
        {create_table, ~"users", [
            #kura_column{name = id, type = id, primary_key = true},
            #kura_column{name = code, type = string}
        ]},
        {create_table, ~"teams", [#kura_column{name = id, type = id, primary_key = true}]},
        {create_table, ~"posts", [
            #kura_column{name = user_code, type = string, references = {~"users", code}},
            #kura_column{name = team_id, type = integer, references = {~"teams", id}}
        ]},
        {alter_table, ~"users", [{rename_column, id, user_id}]}
    ]),
    ?assertEqual({~"users", code}, (col(State, ~"posts", user_code))#kura_column.references),
    ?assertEqual({~"teams", id}, (col(State, ~"posts", team_id))#kura_column.references).

%%====================================================================
%% A composite key is created as a table constraint
%%====================================================================

composite_desired() ->
    #{
        ~"t" => [
            #kura_column{name = b, type = integer, primary_key = true},
            #kura_column{name = a, type = integer, primary_key = true},
            #kura_column{name = c, type = string}
        ]
    }.

diff_creates_a_composite_key_as_a_table_constraint_test() ->
    ?assertEqual(
        {
            [
                {create_table, ~"t",
                    [
                        #kura_column{name = b, type = integer, nullable = false},
                        #kura_column{name = a, type = integer, nullable = false},
                        #kura_column{name = c, type = string}
                    ],
                    [{primary_key, [b, a]}]}
            ],
            [{drop_table, ~"t"}]
        },
        kura_schema_diff:diff(#{}, composite_desired())
    ).

diff_composite_key_round_trips_through_replay_test() ->
    {Up, _Down} = kura_schema_diff:diff(#{}, composite_desired()),
    ?assertEqual({[], []}, kura_schema_diff:diff(replay(Up), composite_desired())).

diff_keeps_a_single_key_inline_test() ->
    Cols = [#kura_column{name = id, type = id, primary_key = true}],
    ?assertMatch(
        {[{create_table, ~"t", Cols}], _}, kura_schema_diff:diff(#{}, #{~"t" => Cols})
    ).

diff_leaves_an_existing_nullable_composite_key_column_alone_test() ->
    %% Postgres already holds every key column NOT NULL, and SQLite has no
    %% ALTER COLUMN to tighten it, so a generated SET NOT NULL would be a
    %% no-op on one and fail on the other.
    State = replay([
        {create_table, ~"t",
            [#kura_column{name = a, type = integer}, #kura_column{name = b, type = integer}], [
                {primary_key, [a, b]}
            ]}
    ]),
    Desired = #{
        ~"t" => [
            #kura_column{name = a, type = integer, primary_key = true, nullable = false},
            #kura_column{name = b, type = integer, primary_key = true}
        ]
    },
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Desired)).

diff_refusal_survives_a_table_name_that_is_not_utf8_test() ->
    Table = binary:copy(<<16#80>>, 70),
    Db = #{Table => [#kura_column{name = id, type = id, primary_key = true}]},
    ?assertError(
        {kura_schema_diff, {primary_key_changed, Table, id, false, ~"_pkey"}},
        kura_schema_diff:diff(Db, #{Table => [#kura_column{name = id, type = id}]})
    ).

format_error_primary_key_hint_pastes_as_erlang_test() ->
    Msg = iolist_to_binary(
        kura_schema_diff:format_error({primary_key_changed, ~"we\"ird\\x", id, false, ~"c\"k"})
    ),
    {match, Snippets} = re:run(
        Msg, "\\{execute, ~\"(?:[^\"\\\\]|\\\\.)*\"\\}", [global, {capture, all, list}]
    ),
    ?assertEqual(
        [
            {execute, ~"ALTER TABLE \"we\"\"ird\\x\" DROP CONSTRAINT \"c\"\"k\""},
            {execute, ~"ALTER TABLE \"we\"\"ird\\x\" ADD PRIMARY KEY (...)"}
        ],
        [eval_snippet(S) || [S] <- Snippets]
    ).

eval_snippet(Snippet) ->
    {ok, Tokens, _} = erl_scan:string(Snippet ++ "."),
    {ok, Exprs} = erl_parse:parse_exprs(Tokens),
    {value, Value, _} = erl_eval:exprs(Exprs, erl_eval:new_bindings()),
    Value.

%%====================================================================
%% The key comes from kura_schema:key/1, so key/0 wins over the flags
%%====================================================================

keyed_schema(Mod, Key, Fields) ->
    stunt:new(Mod, [non_strict]),
    stunt:expect(Mod, table, fun() -> ~"memberships" end),
    stunt:expect(Mod, fields, fun() -> Fields end),
    stunt:expect(Mod, key, fun() -> Key end),
    Mod.

membership_fields() ->
    [
        #kura_field{name = org_id, type = uuid, nullable = false},
        #kura_field{name = user_id, type = uuid, nullable = false},
        #kura_field{name = role, type = string}
    ].

membership_columns() ->
    [
        #kura_column{name = org_id, type = uuid, nullable = false},
        #kura_column{name = user_id, type = uuid, nullable = false},
        #kura_column{name = role, type = string}
    ].

desired_state_takes_a_composite_key_from_key_0_test() ->
    Mod = keyed_schema(membership_k1, [org_id, user_id], membership_fields()),
    try
        Desired = kura_schema_diff:build_desired_state([Mod]),
        {Up, Down} = kura_schema_diff:diff(#{}, Desired),
        ?assertEqual(
            [
                {create_table, ~"memberships", membership_columns(), [
                    {primary_key, [org_id, user_id]}
                ]}
            ],
            Up
        ),
        ?assertEqual([{drop_table, ~"memberships"}], Down),
        ?assertEqual({[], []}, kura_schema_diff:diff(replay(Up), Desired))
    after
        stunt:unload(Mod)
    end.

desired_state_keeps_the_key_0_order_test() ->
    Mod = keyed_schema(membership_k2, [user_id, org_id], membership_fields()),
    try
        {Up, _} = kura_schema_diff:diff(#{}, kura_schema_diff:build_desired_state([Mod])),
        ?assertMatch([{create_table, _, _, [{primary_key, [user_id, org_id]}]}], Up)
    after
        stunt:unload(Mod)
    end.

desired_state_key_0_wins_over_primary_key_flags_test() ->
    Fields = [#kura_field{name = id, type = id, primary_key = true} | membership_fields()],
    Mod = keyed_schema(membership_k3, [org_id, user_id], Fields),
    try
        Desired = kura_schema_diff:build_desired_state([Mod]),
        Db = replay([
            {create_table, ~"memberships",
                [#kura_column{name = id, type = id} | membership_columns()], [
                    {primary_key, [org_id, user_id]}
                ]}
        ]),
        ?assertEqual({[], []}, kura_schema_diff:diff(Db, Desired))
    after
        stunt:unload(Mod)
    end.

desired_state_takes_a_single_key_from_key_0_test() ->
    Mod = keyed_schema(membership_k4, [id], [#kura_field{name = id, type = id}]),
    try
        {Up, _} = kura_schema_diff:diff(#{}, kura_schema_diff:build_desired_state([Mod])),
        ?assertEqual(
            [
                {create_table, ~"memberships", [
                    #kura_column{name = id, type = id, primary_key = true}
                ]}
            ],
            Up
        )
    after
        stunt:unload(Mod)
    end.

desired_state_refuses_a_key_naming_no_field_test() ->
    Mod = keyed_schema(membership_k5, [org_id, nope], membership_fields()),
    try
        ?assertError(
            {kura_schema_diff, {key_unknown_field, membership_k5, nope}},
            kura_schema_diff:build_desired_state([Mod])
        ),
        ?assertNotEqual(
            nomatch,
            string:find(
                lists:flatten(
                    kura_schema_diff:format_error({key_unknown_field, membership_k5, nope})
                ),
                "key/0 names 'nope'"
            )
        )
    after
        stunt:unload(Mod)
    end.

diff_reference_cycle_names_only_tables_in_a_cycle_test() ->
    Ref = fun(T) ->
        #kura_column{
            name = binary_to_atom(<<T/binary, "_id">>), type = integer, references = {T, id}
        }
    end,
    Desired = #{
        ~"a" => [Ref(~"b")],
        ~"b" => [Ref(~"a")],
        ~"m" => [Ref(~"a")],
        ~"c" => [Ref(~"d")],
        ~"d" => [Ref(~"c"), Ref(~"m")],
        ~"n" => [Ref(~"n")]
    },
    ?assertError(
        {kura_schema_diff, {reference_cycle, [~"a", ~"b", ~"c", ~"d"]}},
        kura_schema_diff:diff(#{}, Desired)
    ).

diff_down_is_up_reversed_across_tables_and_columns_test() ->
    Db = #{
        ~"t1" => [#kura_column{name = x, type = integer}, #kura_column{name = y, type = integer}],
        ~"t2" => [#kura_column{name = x, type = integer}]
    },
    Desired = #{
        ~"t1" => [
            #kura_column{name = x, type = bigint, default = 1},
            #kura_column{name = y, type = bigint, default = 2},
            #kura_column{name = z, type = string},
            #kura_column{name = w, type = string}
        ],
        ~"t2" => [#kura_column{name = x, type = integer, default = 3}]
    },
    {_Up, Down} = kura_schema_diff:diff(Db, Desired),
    ?assertEqual(
        [
            {execute, ~"ALTER TABLE \"t2\" ALTER COLUMN \"x\" DROP DEFAULT"},
            {execute, ~"ALTER TABLE \"t1\" ALTER COLUMN \"y\" DROP DEFAULT"},
            {execute, ~"ALTER TABLE \"t1\" ALTER COLUMN \"x\" DROP DEFAULT"},
            {alter_table, ~"t1", [
                {modify_column, y, integer},
                {modify_column, x, integer},
                {drop_column, z},
                {drop_column, w}
            ]}
        ],
        Down
    ).

replay_create_table_check_constraint_is_not_noted_test() ->
    State = replay([
        {create_table, ~"t", [#kura_column{name = b, type = integer}], [{check, ~"b > 0"}]}
    ]),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

desired_state_sees_a_key_0_redefined_in_the_same_vm_test() ->
    Mod = keyed_schema(membership_k6, [org_id, user_id], membership_fields()),
    try
        First = kura_schema_diff:build_desired_state([Mod]),
        ?assertEqual(#{~"memberships" => [org_id, user_id]}, maps:get(keys, First)),
        stunt:expect(Mod, key, fun() -> [user_id] end),
        Second = kura_schema_diff:build_desired_state([Mod]),
        ?assertEqual(#{~"memberships" => [user_id]}, maps:get(keys, Second))
    after
        stunt:unload(Mod)
    end.

%%====================================================================
%% Declared index names (Taure/kura#212)
%%====================================================================

vector_table() ->
    [{create_table, ~"m", [#kura_column{name = e, type = string}]}].

cos_opts() ->
    #{using => hnsw, opclass => vector_cosine_ops, name => ~"m_e_cos"}.

l2_opts() ->
    #{using => hnsw, opclass => vector_l2_ops}.

desired_indexes(State, Table, Indexes) ->
    #{columns => cols(State), indexes => #{Table => Indexes}}.

diff_creates_a_named_index_and_drops_it_by_name_on_down_test() ->
    State = replay(vector_table()),
    ?assertEqual(
        {[{create_index, ~"m", [e], cos_opts()}], [{drop_index, ~"m_e_cos"}]},
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], cos_opts()}]))
    ).

diff_creates_a_plain_named_index_as_a_5_tuple_test() ->
    State = replay(vector_table()),
    Desired = desired_indexes(State, ~"m", [
        {[e], #{unique => true, where => ~"e IS NOT NULL", name => ~"m_e_key"}}
    ]),
    ?assertEqual(
        {
            [{create_index, ~"m_e_key", ~"m", [e], [unique, {where, ~"e IS NOT NULL"}]}],
            [{drop_index, ~"m_e_key"}]
        },
        kura_schema_diff:diff(State, Desired)
    ).

diff_after_a_named_index_was_created_is_empty_test() ->
    Named = [
        {[e], cos_opts()},
        {[e], #{unique => true, name => ~"m_e_key"}},
        {[e], #{unique => false, name => ~"m_e_plain"}},
        {[e], #{concurrently => true, name => ~"m_e_online"}}
    ],
    Base = replay(vector_table()),
    {Up, Down} = kura_schema_diff:diff(Base, desired_indexes(Base, ~"m", Named)),
    Created = replay(vector_table() ++ Up),
    ?assertEqual({[], []}, kura_schema_diff:diff(Created, desired_indexes(Created, ~"m", Named))),
    ?assertEqual([], maps:get(~"m", idxs(replay(vector_table() ++ Up ++ Down)))).

diff_removing_the_named_of_two_indexes_on_a_column_drops_the_named_test() ->
    State = replay(
        vector_table() ++
            [
                {create_index, ~"m", [e], cos_opts()},
                {create_index, ~"m", [e], l2_opts()}
            ]
    ),
    ?assertEqual(
        {[{drop_index, ~"m_e_cos"}], [{create_index, ~"m", [e], cos_opts()}]},
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], l2_opts()}]))
    ).

diff_removing_the_named_of_two_alike_indexes_drops_the_named_test() ->
    State = replay(
        vector_table() ++
            [
                {create_index, ~"m", [e], #{}},
                {create_index, ~"m", [e], #{name => ~"m_e_other"}}
            ]
    ),
    ?assertEqual(
        {[{drop_index, ~"m_e_other"}], [{create_index, ~"m_e_other", ~"m", [e], []}]},
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], #{}}]))
    ),
    ?assertEqual(
        {[{drop_index, ~"m_e_index"}], [{create_index, ~"m", [e], #{}}]},
        kura_schema_diff:diff(
            State, desired_indexes(State, ~"m", [{[e], #{name => ~"m_e_other"}}])
        )
    ).

diff_unnamed_index_does_not_take_a_declared_names_index_test() ->
    State = replay(
        vector_table() ++
            [
                {create_index, ~"m", [e], #{name => ~"m_e_one"}},
                {create_index, ~"m", [e], #{name => ~"m_e_two"}}
            ]
    ),
    Both = desired_indexes(State, ~"m", [{[e], #{}}, {[e], #{name => ~"m_e_one"}}]),
    ?assertEqual({[], []}, kura_schema_diff:diff(State, Both)),
    One = desired_indexes(State, ~"m", [{[e], #{name => ~"m_e_one"}}]),
    ?assertMatch({[{drop_index, ~"m_e_two"}], _}, kura_schema_diff:diff(State, One)).

replay_drop_index_removes_only_the_named_index_test() ->
    Created =
        vector_table() ++
            [
                {create_index, ~"m", [e], cos_opts()},
                {create_index, ~"m", [e], l2_opts()}
            ],
    ?assertEqual(
        [{[e], l2_opts()}],
        maps:get(~"m", idxs(replay(Created ++ [{drop_index, ~"m_e_cos"}])))
    ),
    ?assertEqual(
        [{[e], cos_opts()}],
        maps:get(~"m", idxs(replay(Created ++ [{drop_index, ~"m_e_index"}])))
    ).

diff_renamed_index_is_a_drop_and_a_create_test() ->
    State = replay(vector_table() ++ [{create_index, ~"m", [e], cos_opts()}]),
    Renamed = (cos_opts())#{name => ~"m_e_cosine"},
    ?assertEqual(
        {
            [{drop_index, ~"m_e_cos"}, {create_index, ~"m", [e], Renamed}],
            [{drop_index, ~"m_e_cosine"}, {create_index, ~"m", [e], cos_opts()}]
        },
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], Renamed}]))
    ).

diff_naming_a_generated_index_renames_it_test() ->
    State = replay(vector_table() ++ [{create_index, ~"m", [e], #{}}]),
    ?assertEqual(
        {
            [{drop_index, ~"m_e_index"}, {create_index, ~"m_e_by", ~"m", [e], []}],
            [{drop_index, ~"m_e_by"}, {create_index, ~"m", [e], #{}}]
        },
        kura_schema_diff:diff(
            State, desired_indexes(State, ~"m", [{[e], #{name => ~"m_e_by"}}])
        )
    ).

diff_options_only_change_is_a_drop_and_a_create_test_() ->
    Old = cos_opts(),
    Changes = [
        {"using", Old#{using => ivfflat}},
        {"opclass", Old#{opclass => vector_ip_ops}},
        {"with", Old#{with => #{m => 32}}},
        {"with value", Old#{with => #{m => 16}}}
    ],
    Base = vector_table() ++ [{create_index, ~"m", [e], Old#{with => #{m => 8}}}],
    [
        {Label,
            ?_assertEqual(
                {
                    [{drop_index, ~"m_e_cos"}, {create_index, ~"m", [e], New}],
                    [
                        {drop_index, ~"m_e_cos"},
                        {create_index, ~"m", [e], Old#{with => #{m => 8}}}
                    ]
                },
                begin
                    State = replay(Base),
                    kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], New}]))
                end
            )}
     || {Label, New} <- Changes
    ].

diff_unnamed_options_change_keeps_the_generated_name_test() ->
    State = replay(vector_table() ++ [{create_index, ~"m", [e], #{using => hnsw}}]),
    ?assertEqual(
        {
            [{drop_index, ~"m_e_index"}, {create_index, ~"m", [e], #{using => gin}}],
            [{drop_index, ~"m_e_index"}, {create_index, ~"m", [e], #{using => hnsw}}]
        },
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], #{using => gin}}]))
    ).

diff_without_a_name_keeps_the_generated_name_test() ->
    State = replay(vector_table()),
    ?assertEqual(
        {[{create_index, ~"m", [e], #{unique => true}}], [{drop_index, ~"m_e_index"}]},
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], #{unique => true}}]))
    ).

build_desired_state_refuses_an_invalid_index_name_test_() ->
    [
        {lists:flatten(io_lib:format("~0p", [Name])), fun() -> assert_invalid_index_name(Name) end}
     || Name <- [~"", m_e_atom, "m_e_list", 42, binary:copy(~"x", 64)]
    ].

assert_invalid_index_name(Name) ->
    stunt:new(idx_bad_name_schema, [non_strict]),
    try
        stunt:expect(idx_bad_name_schema, table, fun() -> ~"m" end),
        stunt:expect(idx_bad_name_schema, fields, fun() ->
            [#kura_field{name = e, type = string}]
        end),
        stunt:expect(idx_bad_name_schema, indexes, fun() -> [{[e], #{name => Name}}] end),
        ?assertError(
            {kura_schema_diff, {invalid_index_name, idx_bad_name_schema, Name}},
            kura_schema_diff:build_desired_state([idx_bad_name_schema])
        )
    after
        stunt:unload(idx_bad_name_schema)
    end.

build_desired_state_accepts_a_named_index_in_list_form_test() ->
    stunt:new(idx_list_name_schema, [non_strict]),
    try
        stunt:expect(idx_list_name_schema, table, fun() -> ~"m" end),
        stunt:expect(idx_list_name_schema, fields, fun() ->
            [#kura_field{name = e, type = string}]
        end),
        stunt:expect(idx_list_name_schema, indexes, fun() ->
            [{[e], [unique, {name, ~"m_e_key"}]}, {[e], [{name, ""}]}]
        end),
        ?assertError(
            {kura_schema_diff, {invalid_index_name, idx_list_name_schema, ""}},
            kura_schema_diff:build_desired_state([idx_list_name_schema])
        )
    after
        stunt:unload(idx_list_name_schema)
    end.

format_error_invalid_index_name_test() ->
    ?assertEqual(
        "s: indexes/0 declares index name \"x\", which is not a binary of 1 to 63 bytes",
        lists:flatten(kura_schema_diff:format_error({invalid_index_name, s, "x"}))
    ).

diff_unnamed_index_does_not_take_an_index_whose_name_is_declared_test() ->
    State = replay(
        vector_table() ++ [{create_index, ~"m", [e], #{using => hnsw, name => ~"m_e_cos"}}]
    ),
    Desired = desired_indexes(State, ~"m", [{[e], #{using => hnsw}}, {[e], cos_opts()}]),
    ?assertEqual(
        {
            [
                {drop_index, ~"m_e_cos"},
                {create_index, ~"m", [e], #{using => hnsw}},
                {create_index, ~"m", [e], cos_opts()}
            ],
            [
                {drop_index, ~"m_e_cos"},
                {drop_index, ~"m_e_index"},
                {create_index, ~"m", [e], #{using => hnsw, name => ~"m_e_cos"}}
            ]
        },
        kura_schema_diff:diff(State, Desired)
    ).

diff_changed_named_index_beside_a_new_alike_unnamed_one_test() ->
    State = replay(vector_table() ++ [{create_index, ~"m", [e], #{name => ~"m_e_by"}}]),
    Desired = desired_indexes(State, ~"m", [
        {[e], #{name => ~"m_e_by", using => hash}}, {[e], #{}}
    ]),
    ?assertEqual(
        {
            [
                {drop_index, ~"m_e_by"},
                {create_index, ~"m", [e], #{name => ~"m_e_by", using => hash}},
                {create_index, ~"m", [e], #{}}
            ],
            [
                {drop_index, ~"m_e_index"},
                {drop_index, ~"m_e_by"},
                {create_index, ~"m_e_by", ~"m", [e], []}
            ]
        },
        kura_schema_diff:diff(State, Desired)
    ).

diff_concurrently_is_not_part_of_an_index_test_() ->
    Cases = [
        {"turned on, named", #{name => ~"m_e_by"}, #{name => ~"m_e_by", concurrently => true}},
        {"turned off", #{concurrently => true}, #{}},
        {"turned on", #{}, #{concurrently => true}}
    ],
    [
        {Label,
            ?_assertEqual(
                {[], []},
                begin
                    State = replay(vector_table() ++ [{create_index, ~"m", [e], Db}]),
                    kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], Want}]))
                end
            )}
     || {Label, Db, Want} <- Cases
    ].

diff_new_index_keeps_concurrently_test() ->
    State = replay(vector_table()),
    Desired = desired_indexes(State, ~"m", [
        {[e], #{concurrently => true}},
        {[e], #{concurrently => true, unique => true, name => ~"m_e_key"}},
        {[e], #{concurrently => false, using => gin}}
    ]),
    ?assertEqual(
        [
            {create_index, ~"m", [e], #{concurrently => true}},
            {create_index, ~"m_e_key", ~"m", [e], [unique, concurrently]},
            {create_index, ~"m", [e], #{using => gin}}
        ],
        element(1, kura_schema_diff:diff(State, Desired))
    ).

diff_dropping_a_declared_name_keeps_the_index_test() ->
    State = replay(vector_table() ++ [{create_index, ~"m", [e], cos_opts()}]),
    Unnamed = maps:without([name], cos_opts()),
    ?assertEqual(
        {[], []}, kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], Unnamed}]))
    ).

replay_5_tuple_concurrently_is_kept_test() ->
    State = replay(vector_table() ++ [{create_index, ~"m_e_on", ~"m", [e], [concurrently]}]),
    ?assertEqual(
        [{[e], #{concurrently => true, name => ~"m_e_on"}}], maps:get(~"m", idxs(State))
    ).

index_schema(Mod, Table, Indexes) ->
    stunt:new(Mod, [non_strict]),
    stunt:expect(Mod, table, fun() -> Table end),
    stunt:expect(Mod, fields, fun() ->
        [#kura_field{name = e, type = string}, #kura_field{name = f, type = string}]
    end),
    stunt:expect(Mod, indexes, fun() -> Indexes end).

desired_index_state(Schemas) ->
    Mods = [Mod || {Mod, _, _} <- Schemas],
    try
        [index_schema(Mod, Table, Indexes) || {Mod, Table, Indexes} <- Schemas],
        kura_schema_diff:build_desired_state(Mods)
    after
        [stunt:unload(Mod) || Mod <- Mods]
    end.

build_desired_state_accepts_index_names_of_1_to_63_bytes_test() ->
    Long = binary:copy(~"x", 63),
    State = desired_index_state([
        {idx_name_length_schema, ~"m", [{[e], #{name => Long}}, {[f], #{name => ~"y"}}]}
    ]),
    ?assertEqual(
        [{[e], #{name => Long}}, {[f], #{name => ~"y"}}], maps:get(~"m", idxs(State))
    ),
    ?assertNot(maps:is_key(index_names, State)).

build_desired_state_refuses_a_duplicate_index_name_test_() ->
    Cases = [
        {"two declared", [{idx_dup_a, ~"m", [{[e], #{name => ~"dup"}}, {[f], #{name => ~"dup"}}]}],
            idx_dup_a, ~"dup"},
        {"declared as another's generated",
            [{idx_dup_b, ~"m", [{[e], #{}}, {[f], #{name => ~"m_e_index"}}]}], idx_dup_b,
            ~"m_e_index"},
        {"two unnamed alike", [{idx_dup_c, ~"m", [{[e], #{}}, {[e], #{unique => true}}]}],
            idx_dup_c, ~"m_e_index"},
        {"across tables",
            [
                {idx_dup_d, ~"m", [{[e], #{name => ~"shared"}}]},
                {idx_dup_e, ~"n", [{[f], #{name => ~"shared"}}]}
            ],
            idx_dup_e, ~"shared"}
    ],
    [
        {Label,
            ?_assertError(
                {kura_schema_diff, {duplicate_index_name, Mod, Name}},
                desired_index_state(Schemas)
            )}
     || {Label, Schemas, Mod, Name} <- Cases
    ].

build_desired_state_takes_distinct_index_names_across_tables_test() ->
    State = desired_index_state([
        {idx_distinct_m, ~"m", [{[e], #{}}, {[e], #{name => ~"m_e_by"}}]},
        {idx_distinct_n, ~"n", [{[e], #{}}]}
    ]),
    ?assertEqual(2, length(maps:get(~"m", idxs(State)))),
    ?assertEqual([{[e], #{}}], maps:get(~"n", idxs(State))).

format_error_duplicate_index_name_test() ->
    ?assertEqual(
        "s: indexes/0 declares index name <<\"dup\">>, which another index already takes",
        lists:flatten(kura_schema_diff:format_error({duplicate_index_name, s, ~"dup"}))
    ).

replay_atom_named_index_create_and_drop_test() ->
    Created = replay(vector_table() ++ [{create_index, m_e_key, ~"m", [e], []}]),
    ?assertEqual([{[e], #{name => ~"m_e_key"}}], maps:get(~"m", idxs(Created))),
    ?assertEqual(
        {[], []},
        kura_schema_diff:diff(
            Created, desired_indexes(Created, ~"m", [{[e], #{name => ~"m_e_key"}}])
        )
    ),
    Dropped = replay(
        vector_table() ++ [{create_index, m_e_key, ~"m", [e], []}, {drop_index, m_e_key}]
    ),
    ?assertEqual([], maps:get(~"m", idxs(Dropped))),
    ?assertEqual({[], []}, kura_schema_diff:diff(Dropped, desired_indexes(Dropped, ~"m", []))).

replay_keeps_a_long_5_tuple_name_test() ->
    Long = binary:copy(~"y", 70),
    Created = vector_table() ++ [{create_index, Long, ~"m", [e], []}],
    ?assertEqual([{[e], #{name => Long}}], maps:get(~"m", idxs(replay(Created)))),
    ?assertEqual([], maps:get(~"m", idxs(replay(Created ++ [{drop_index, Long}])))).

diff_unnamed_index_keeps_the_generated_name_over_an_alike_one_test() ->
    State = replay(
        vector_table() ++
            [
                {create_index, ~"legacy_e", ~"m", [e], []},
                {create_index, ~"m", [e], #{}}
            ]
    ),
    ?assertEqual(
        {[{drop_index, ~"legacy_e"}], [{create_index, ~"legacy_e", ~"m", [e], []}]},
        kura_schema_diff:diff(State, desired_indexes(State, ~"m", [{[e], #{}}]))
    ).

%%====================================================================
%% required_extensions tests
%%====================================================================

replayed(Mods) ->
    [stunt:new(M, [non_strict]) || {M, _} <- Mods],
    [stunt:expect(M, up, fun() -> Ops end) || {M, Ops} <- Mods],
    try
        kura_schema_diff:build_db_state([M || {M, _} <- Mods])
    after
        stunt:unload([M || {M, _} <- Mods])
    end.

replayed(Mod, Ops) ->
    replayed([{Mod, Ops}]).

vector_table(Table, Type) ->
    {create_table, Table, [
        #kura_column{name = id, type = id, primary_key = true},
        #kura_column{name = embedding, type = Type}
    ]}.

required_extensions_for_the_first_vector_column_test_() ->
    Empty = kura_schema_diff:build_db_state([]),
    Plain = replayed(m_vx_plain, [{create_table, ~"t", [#kura_column{name = id, type = id}]}]),
    AddCol = {alter_table, ~"t", [{add_column, #kura_column{name = e, type = {vector, 3}}}]},
    Modify = {alter_table, ~"t", [{modify_column, e, vector}]},
    Req = fun kura_schema_diff:required_extensions/2,
    [
        ?_assertEqual([~"vector"], Req(Empty, [vector_table(~"v", {vector, 3})])),
        ?_assertEqual([~"vector"], Req(Empty, [vector_table(~"v", vector)])),
        ?_assertEqual(
            [~"vector"],
            Req(Empty, [{create_table, ~"v", [#kura_column{name = e, type = {vector, 3}}], []}])
        ),
        ?_assertEqual([~"vector"], Req(Empty, [vector_table(~"v", {array, {vector, 3}})])),
        ?_assertEqual(
            [~"vector"], Req(Empty, [vector_table(~"v", vector), vector_table(~"w", vector)])
        ),
        ?_assertEqual([~"vector"], Req(Plain, [AddCol])),
        ?_assertEqual([~"vector"], Req(Plain, [Modify])),
        ?_assertEqual([], Req(Empty, [vector_table(~"v", text)])),
        ?_assertEqual([], Req(Empty, []))
    ].

required_extensions_not_once_history_has_one_test_() ->
    New = [vector_table(~"b", {vector, 3})],
    WithColumn = replayed(m_vx_col, [vector_table(~"a", {vector, 3})]),
    Dropped = replayed([
        {m_vx_1, [vector_table(~"a", {vector, 3})]},
        {m_vx_2, [{alter_table, ~"a", [{drop_column, embedding}]}]}
    ]),
    Created = [
        replayed(m_vx_ext, [{execute, SQL}])
     || SQL <- [
            ~"CREATE EXTENSION vector",
            ~"CREATE EXTENSION IF NOT EXISTS vector;",
            ~"create extension if not exists \"vector\" with schema public",
            ~"CREATE EXTENSION\n  vector"
        ]
    ],
    Other = [
        replayed(m_vx_other, [{execute, SQL}])
     || SQL <- [
            ~"CREATE EXTENSION pg_trgm",
            ~"CREATE EXTENSION vectorize",
            ~"CREATE EXTENSION \"Vector\"",
            ~"SELECT 'CREATE EXTENSION vector'"
        ]
    ],
    Req = fun kura_schema_diff:required_extensions/2,
    [?_assertEqual([], Req(S, New)) || S <- [WithColumn, Dropped | Created]] ++
        [?_assertEqual([~"vector"], Req(S, New)) || S <- Other].

replay_records_any_extension_test() ->
    State = replayed(m_vx_trgm, [{execute, ~"CREATE EXTENSION IF NOT EXISTS pg_trgm"}]),
    ?assertEqual(#{~"pg_trgm" => true}, maps:get(extensions, State)),
    ?assertEqual([], kura_schema_diff:unreplayed_executes(State)).

required_extensions_keeps_an_earlier_extension_test() ->
    State = replayed([
        {m_vx_a, [{execute, ~"CREATE EXTENSION vector"}]},
        {m_vx_b, [{execute, ~"CREATE EXTENSION pg_trgm"}]}
    ]),
    ?assertEqual(
        [], kura_schema_diff:required_extensions(State, [vector_table(~"b", {vector, 3})])
    ).
