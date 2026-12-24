-module(kura_schema_diff).
-moduledoc """
Diffs the state a migration history builds against the state the schema
modules describe, giving the operations of the migration between them.
`rebar3 kura compile` and `rebar3 kura check` run it.
""".

-include_lib("kura/include/kura.hrl").

-export([
    build_db_state/1,
    build_desired_state/1,
    diff/2,
    embedded_schemas/1,
    field_to_column/1,
    format_error/1,
    required_extensions/2,
    unreplayed_executes/1,
    unsupported_schemas/1
]).

%% Identifiers quoted the way the generator writes them, or bare the way a
%% hand-written migration usually does. The two forms capture separately
%% because PostgreSQL folds only the bare one to lower case.
-define(IDENT, "(?:\"((?:[^\"]|\"\")+)\"|([A-Za-z_][A-Za-z0-9_$]*))").
-define(ALTER_COLUMN_RE, <<
    "(?is)^ALTER\\s+TABLE\\s+", ?IDENT, "\\s+ALTER\\s+(?:COLUMN\\s+)?", ?IDENT, "\\s+(.+)$"
>>).
-define(ADD_FK_RE, <<
    "(?is)^ALTER\\s+TABLE\\s+",
    ?IDENT,
    "\\s+ADD\\s+(?:CONSTRAINT\\s+",
    ?IDENT,
    "\\s+)?FOREIGN\\s+KEY\\s*\\(\\s*",
    ?IDENT,
    "\\s*\\)\\s*REFERENCES\\s+",
    ?IDENT,
    "\\s*\\(\\s*",
    ?IDENT,
    "\\s*\\)(.*)$"
>>).
-define(ADD_PK_RE, <<
    "(?is)^ALTER\\s+TABLE\\s+",
    ?IDENT,
    "\\s+ADD\\s+(?:CONSTRAINT\\s+",
    ?IDENT,
    "\\s+)?PRIMARY\\s+KEY\\s*\\((.+)\\)$"
>>).
-define(IDENT_LIST_RE, <<"(?s)^\\s*", ?IDENT, "\\s*(?:,(.+))?$">>).
-define(CREATE_EXTENSION_RE,
    <<"(?is)^CREATE\\s+EXTENSION\\s+(?:IF\\s+NOT\\s+EXISTS\\s+)?", ?IDENT, "(?:\\s.*)?$">>
).
-define(DROP_CONSTRAINT_RE,
    <<"(?is)^ALTER\\s+TABLE\\s+", ?IDENT, "\\s+DROP\\s+CONSTRAINT\\s+", ?IDENT, "$">>
).
%% Statements that cannot change a column, a default, a key or an index.
-define(NEUTRAL_RE, <<
    "(?is)^(?:"
    "CREATE\\s+(?:OR\\s+REPLACE\\s+)?(?:CONSTRAINT\\s+)?TRIGGER"
    "|CREATE\\s+(?:OR\\s+REPLACE\\s+)?(?:FUNCTION|PROCEDURE)"
    "|DROP\\s+(?:TRIGGER|FUNCTION|PROCEDURE|POLICY)"
    "|(?:CREATE|ALTER)\\s+POLICY"
    "|GRANT|REVOKE|COMMENT\\s+ON"
    ")\\s"
>>).
-define(NEUTRAL_ALTER_TABLE_RE, <<
    "(?is)^ALTER\\s+TABLE\\s+(?:ONLY\\s+)?",
    ?IDENT,
    "\\s+(?:(?:ENABLE|DISABLE)\\s+(?:(?:ALWAYS|REPLICA)\\s+)?TRIGGER\\s+[^\\s,]+"
    "|(?:ENABLE|DISABLE|FORCE|NO\\s+FORCE)\\s+ROW\\s+LEVEL\\s+SECURITY)$"
>>).

-doc """
The name of a column. A field's own name is an atom; a field stored under
another name (`column = ~"..."`) names its column by that binary, and no atom
is made of it. Two names are the same column when their text is the same.
""".
-type name() :: atom() | binary().
-doc "Columns by table name.".
-type col_state() :: #{binary() => [#kura_column{}]}.
-doc "An index: its columns and its options.".
-type index_entry() :: {[name()], map()}.
-doc "Indexes by table name.".
-type index_state() :: #{binary() => [index_entry()]}.
-doc "A foreign key, by table and column.".
-type fk_key() :: {binary(), name()}.
-doc "The tables, columns, indexes and keys replayed from migrations by `build_db_state/1`, or described by schemas in `build_desired_state/1`.".
-type db_state() :: #{
    columns => col_state(),
    indexes => index_state(),
    unsupported => [{module(), term()}],
    fk_names => #{fk_key() => binary()},
    fk_unowned => #{fk_key() => true},
    pk_names => #{binary() => binary()},
    keys => #{binary() => [name()]},
    embedded => [embedded()],
    unreplayed => [binary()],
    extensions => #{binary() => true}
}.
-doc "A schema another embeds, the first schema that does, and what the generator did with it (see `embedded_schemas/1`).".
-type embedded() :: {module(), module(), skipped | {table, binary()}}.
-doc "A table constraint of `create_table/4`: a primary key, a unique key or a check.".
-type constraint() :: {primary_key, [name()]} | {unique, [name()]} | {check, binary()}.
-doc "A migration operation, as a migration's `up/0` and `down/0` return.".
-type operation() ::
    {create_table, binary(), [#kura_column{}]}
    | {create_table, binary(), [#kura_column{}], [constraint()]}
    | {drop_table, binary()}
    | {alter_table, binary(), [alter_op()]}
    | {create_index, binary(), [name()], map()}
    | {create_index, binary(), binary(), [name()], [atom() | {atom(), term()}]}
    | {drop_index, binary()}
    | {execute, binary()}.
-doc "A change to one column in an `alter_table` operation.".
-type alter_op() ::
    {add_column, #kura_column{}}
    | {drop_column, name()}
    | {rename_column, name(), name()}
    | {modify_column, name(), kura_types:kura_type()}.

-export_type([db_state/0, operation/0, alter_op/0, embedded/0, name/0, constraint/0]).

-doc """
Replays the `up/0` operations of migration modules, in module name order, to
build the state the database is in once they have all run.
""".
-spec build_db_state([module()]) -> db_state().
build_db_state(MigModules) ->
    Sorted = lists:sort(
        fun(A, B) ->
            atom_to_list(A) =< atom_to_list(B)
        end,
        MigModules
    ),
    lists:foldl(
        fun(Mod, Acc) ->
            Ops = Mod:up(),
            note_extensions(apply_ops(Ops, Acc))
        end,
        #{
            extensions => #{},
            columns => #{},
            indexes => #{},
            fk_names => #{},
            fk_unowned => #{},
            pk_names => #{},
            unreplayed => []
        },
        Sorted
    ).

-doc """
The state schema modules describe: their tables, columns, indexes and keys.
A module another schema embeds and that has no table of its own, either no
`table/0` or the `~"_embedded"` placeholder older kura guides gave embeds,
gets none.

```erlang
1> kura_schema_diff:build_desired_state([]).
#{columns => #{},embedded => [],indexes => #{},keys => #{},unsupported => []}
```
""".
-spec build_desired_state([module()]) -> db_state().
build_desired_state(SchemaModules) ->
    Embedded = embed_targets(SchemaModules),
    Skipped = [M || {M, _Parent, skipped} <- Embedded],
    State = lists:foldl(
        fun desired_state_for/2,
        #{
            columns => #{},
            indexes => #{},
            keys => #{},
            unsupported => [],
            embedded => Embedded,
            index_names => #{}
        },
        [M || M <- SchemaModules, not lists:member(M, Skipped)]
    ),
    maps:remove(index_names, State).

-spec embed_targets([module()]) -> [embedded()].
embed_targets(SchemaModules) ->
    Pairs = [
        {Embedded, Parent}
     || Parent <- SchemaModules,
        #kura_embed{schema = Embedded} <- schema_embeds(Parent),
        lists:member(Embedded, SchemaModules)
    ],
    [{Mod, Parent, embedded_table(Mod)} || {Mod, Parent} <- first_parent(Pairs)].

%% One entry per embedded module, paired with the first schema that embeds it.
-spec first_parent([{module(), module()}]) -> [{module(), module()}].
first_parent(Pairs) ->
    lists:sort(maps:to_list(maps:from_list(lists:reverse(Pairs)))).

-spec embedded_table(module()) -> skipped | {table, binary()}.
embedded_table(Mod) ->
    case erlang:function_exported(Mod, table, 0) of
        false ->
            skipped;
        true ->
            case Mod:table() of
                ~"_embedded" -> skipped;
                Table -> {table, Table}
            end
    end.

%% embeds/0 is user code, so a raise names the schema, as associations/0 does.
-spec schema_embeds(module()) -> [#kura_embed{}].
schema_embeds(Mod) ->
    case erlang:function_exported(Mod, embeds, 0) of
        false ->
            [];
        true ->
            try
                Mod:embeds()
            catch
                Class:Reason ->
                    error({kura_schema_diff, {embeds_failed, Mod, Class, Reason}})
            end
    end.

%% An embed is stored in a jsonb column named after it, which is the column
%% kura_schema:column_map/1 reads and writes. A field of the same name
%% declares that column with its own type and nullability, but kura ignores
%% its `column`, so the generator does too.
-spec field_columns([#kura_field{}], [name()], [#kura_embed{}]) -> [#kura_column{}].
field_columns(Fields, Key, Embeds) ->
    EmbedNames = [E#kura_embed.name || E <- Embeds],
    FieldColumns = [
        with_key(field_to_column(embed_field(F, EmbedNames)), Key)
     || F <- Fields, F#kura_field.virtual =/= true
    ],
    FieldNames = [F#kura_field.name || F <- Fields, F#kura_field.virtual =/= true],
    FieldColumns ++
        [
            #kura_column{name = Name, type = jsonb}
         || Name <- EmbedNames, not lists:member(Name, FieldNames)
        ].

-spec embed_field(#kura_field{}, [atom()]) -> #kura_field{}.
embed_field(#kura_field{name = Name} = F, EmbedNames) ->
    case lists:member(Name, EmbedNames) of
        true -> F#kura_field{column = undefined};
        false -> F
    end.

%% A schema the generator can never express is refused on its own rather than
%% aborting the run: one composite foreign key must not stop every other table
%% in the application being checked for drift. Everything else is a mistake the
%% author can fix, so it still aborts.
desired_state_for(
    Mod,
    #{
        columns := ColAcc,
        indexes := IdxAcc,
        keys := KeyAcc,
        unsupported := Unsup,
        index_names := Claimed
    } = Acc
) ->
    try
        Table = Mod:table(),
        Fields = Mod:fields(),
        Key = schema_key(Mod, Fields),
        Columns = field_columns(Fields, Key, schema_embeds(Mod)),
        Enriched = enrich_with_associations(Mod, Columns),
        Declared = extract_indexes(Mod),
        ok = check_index_columns(Mod, Declared, Enriched),
        ok = check_index_names(Mod, Declared),
        %% indexes/0 may name by an atom a column its field names by a binary.
        Indexes = [
            {[column_name(Col, Enriched) || Col <- Cols], Opts}
         || {Cols, Opts} <- Declared
        ],
        Names = [index_name(Table, Cols, Opts) || {Cols, Opts} <- normalize_indexes(Indexes)],
        Acc#{
            columns => ColAcc#{Table => Enriched},
            indexes => IdxAcc#{Table => Indexes},
            keys => KeyAcc#{Table => Key},
            index_names => claim_index_names(Mod, Names, Claimed)
        }
    catch
        error:{kura_schema_diff, {composite_assoc_unsupported, _, _} = Reason} ->
            Acc#{unsupported => Unsup ++ [{Mod, Reason}]};
        error:{kura_schema_diff, {composite_target_key, _, _, _, _} = Reason} ->
            Acc#{unsupported => Unsup ++ [{Mod, Reason}]}
    end.

-spec schema_key(module(), [#kura_field{}]) -> [name()].
schema_key(Mod, Fields) ->
    Names = declared_key(Mod),
    [key_column(Mod, Name, Fields) || Name <- Names].

-spec key_column(module(), atom(), [#kura_field{}]) -> name().
key_column(Mod, Name, Fields) ->
    case [F || F <- Fields, F#kura_field.name =:= Name] of
        [Field | _] -> (field_to_column(Field))#kura_column.name;
        [] -> error({kura_schema_diff, {key_unknown_field, Mod, Name}})
    end.

-spec with_key(#kura_column{}, [name()]) -> #kura_column{}.
with_key(Col, Key) ->
    Col#kura_column{primary_key = lists:member(Col#kura_column.name, Key)}.

-doc """
Schemas excluded from a desired state because the generator cannot express
them, paired with the reason. Render each with `format_error/1`.
""".
-spec unsupported_schemas(db_state()) -> [{module(), term()}].
unsupported_schemas(State) ->
    maps:get(unsupported, State, []).

-doc """
Schema modules another schema embeds, each with the first schema that does
and what the generator did with it: `skipped` when it has no table of its own
(no `table/0`, or the `~"_embedded"` placeholder), so it is left out of the
desired state, or `{table, Table}` when it names a real table, which is still
generated.
""".
-spec embedded_schemas(db_state()) -> [embedded()].
embedded_schemas(State) ->
    maps:get(embedded, State, []).

-doc """
`execute` statements in the migration history that name a known table but
match no shape replay understands, so drift reported on that table may be
false. See the README for the shapes it does understand. A `create_table/4`
unique or check constraint is listed too, rendered as the clause it adds.
""".
-spec unreplayed_executes(db_state()) -> [binary()].
unreplayed_executes(State) ->
    maps:get(unreplayed, State, []).

-doc """
The extensions the column types `UpOps` add need, such as `vector` for a
pgvector column, less those the history already needs or creates: a replayed
table once had a column of such a type, or a replayed `execute` runs
`CREATE EXTENSION`.
""".
-spec required_extensions(db_state(), [operation()]) -> [binary()].
required_extensions(DbState, UpOps) ->
    Known = maps:get(extensions, DbState, #{}),
    [E || E <- type_extensions(added_types(UpOps)), not is_map_key(E, Known)].

added_types(Ops) ->
    [C#kura_column.type || {create_table, _, Cols} <- Ops, C <- Cols] ++
        [C#kura_column.type || {create_table, _, Cols, _} <- Ops, C <- Cols] ++
        [
            Type
         || {alter_table, _, AlterOps} <- Ops,
            Type <-
                [C#kura_column.type || {add_column, C} <- AlterOps] ++
                    [T || {modify_column, _, T} <- AlterOps]
        ].

%% One-way, so dropping the last such column does not ask for it again.
note_extensions(#{columns := Cols} = State) ->
    Seen = type_extensions([C#kura_column.type || Table <- maps:values(Cols), C <- Table]),
    State#{extensions => maps:merge(maps:get(extensions, State, #{}), maps:from_keys(Seen, true))}.

type_extensions(Types) ->
    lists:usort([E || T <- Types, E <- [extension_for(T)], E =/= none]).

extension_for(vector) -> ~"vector";
extension_for({vector, _}) -> ~"vector";
extension_for({array, Inner}) -> extension_for(Inner);
extension_for(_) -> none.

%% Otherwise dropping a field emits drop_column and the index declared on it
%% comes back as a create_index on a column that no longer exists.
check_index_columns(Mod, Indexes, Columns) ->
    case [Col || {Cols, _} <- Indexes, Col <- Cols, find_column(Col, Columns) =:= error] of
        [] -> ok;
        [Col | _] -> error({kura_schema_diff, {index_unknown_column, Mod, Col}})
    end.

check_index_names(Mod, Indexes) ->
    Invalid = [
        N
     || {_, Opts} <- normalize_indexes(Indexes), #{name := N} <- [Opts], not valid_index_name(N)
    ],
    case Invalid of
        [] -> ok;
        [Name | _] -> error({kura_schema_diff, {invalid_index_name, Mod, Name}})
    end.

valid_index_name(Name) ->
    is_binary(Name) andalso byte_size(Name) > 0 andalso byte_size(Name) =< 63.

%% Index names are per Postgres schema, so across tables too.
claim_index_names(Mod, Names, Claimed) ->
    case [N || N <- Names, is_map_key(N, Claimed)] ++ (Names -- lists:usort(Names)) of
        [] -> maps:merge(Claimed, maps:from_keys(Names, Mod));
        [Name | _] -> error({kura_schema_diff, {duplicate_index_name, Mod, Name}})
    end.

-spec extract_indexes(module()) -> [index_entry()].
extract_indexes(Mod) ->
    case erlang:function_exported(Mod, indexes, 0) of
        false ->
            [];
        true ->
            try
                Mod:indexes()
            catch
                _:_ -> []
            end
    end.

-doc """
Diffs a replayed state against a desired one, returning the operations of
the migration's `up/0` and `down/0`. Both are empty when nothing changed.

```erlang
1> kura_schema_diff:diff(#{}, #{}).
{[],[]}
```
""".
-spec diff(db_state() | col_state(), db_state() | col_state()) -> {[operation()], [operation()]}.
diff(Replayed, DesiredState) ->
    DesiredCols = maps:get(columns, ensure_structured(DesiredState), #{}),
    DbState = named_as(ensure_structured(Replayed), DesiredCols),
    DbCols = maps:get(columns, DbState, #{}),
    DbIdx = maps:get(indexes, DbState, #{}),
    DesiredIdx = maps:get(indexes, ensure_structured(DesiredState), #{}),
    FkMeta = {maps:get(fk_names, DbState, #{}), maps:get(fk_unowned, DbState, #{})},
    PkNames = maps:get(pk_names, DbState, #{}),
    DesiredKeys = maps:get(keys, DesiredState, #{}),

    %% New tables: in desired but not in DB
    NewTables = lists:sort(maps:keys(DesiredCols) -- maps:keys(DbCols)),
    CreateOrder = create_order(NewTables, DesiredCols),
    CreateUp = [
        create_table(Table, maps:get(Table, DesiredCols), maps:get(Table, DesiredKeys, undefined))
     || Table <- CreateOrder
    ],
    CreateDown = [{drop_table, Table} || Table <- lists:reverse(CreateOrder)],

    %% Existing tables: diff columns
    ExistingTables = maps:keys(DesiredCols) -- NewTables,
    {AlterUp, AlterDown, ExecUp, ExecDown} = lists:foldl(
        fun(Table, {AUpAcc, ADownAcc, EUpAcc, EDownAcc}) ->
            DbTableCols = maps:get(Table, DbCols, []),
            DesiredTableCols = maps:get(Table, DesiredCols),
            ok = assert_primary_key_kept(Table, DbTableCols, DesiredTableCols, PkNames),
            case diff_columns(Table, DbTableCols, DesiredTableCols, FkMeta) of
                {[], [], [], []} ->
                    {AUpAcc, ADownAcc, EUpAcc, EDownAcc};
                {ColUp, ColDown, EU, ED} ->
                    AUp2 =
                        case ColUp of
                            [] -> AUpAcc;
                            _ -> AUpAcc ++ [{alter_table, Table, ColUp}]
                        end,
                    ADown2 =
                        case ColDown of
                            [] -> ADownAcc;
                            _ -> [{alter_table, Table, ColDown} | ADownAcc]
                        end,
                    {AUp2, ADown2, EUpAcc ++ EU, ED ++ EDownAcc}
            end
        end,
        {[], [], [], []},
        lists:sort(ExistingTables)
    ),

    %% Index diffing: all tables (new + existing)
    AllDesiredTables = maps:keys(DesiredCols),
    IdxOps = [
        {
            diff_indexes(Table, maps:get(Table, DbIdx, []), maps:get(Table, DesiredIdx, [])),
            lists:member(Table, NewTables)
        }
     || Table <- lists:sort(AllDesiredTables)
    ],
    IdxUp = lists:append([IU || {{IU, _}, _} <- IdxOps]),
    %% down/0 drops a new table, and its indexes with it.
    IdxDown = lists:reverse(lists:append([ID || {{_, ID}, false} <- IdxOps])),
    {IdxDropUp, IdxCreateUp} = lists:partition(fun is_drop_index/1, IdxUp),
    {IdxDropDown, IdxCreateDown} = lists:partition(fun is_drop_index/1, IdxDown),

    %% Index drops go before the column ops and creates after them. Postgres
    %% drops an index along with a column it covers, so a later drop_index
    %% raises 42704; SQLite refuses to drop an indexed column at all.
    %%
    %% down/0 undoes each step of up/0 in the reverse order, across groups,
    %% tables and columns: a new table cannot be dropped while a column or
    %% foreign key added in the same migration still references it. A
    %% foreign key change is one step, so its undo still drops before it adds.
    {
        IdxDropUp ++ CreateUp ++ AlterUp ++ ExecUp ++ IdxCreateUp,
        IdxDropDown ++ ExecDown ++ AlterDown ++ CreateDown ++ IdxCreateDown
    }.

%% kura writes PRIMARY KEY inline on each column that has primary_key set,
%% which for a composite key declares the key twice and fails. A composite
%% key is a table constraint instead, in the order key/0 gives or else the
%% order of the fields.
%% Its columns are written NOT NULL: SQLite, unlike PostgreSQL, lets a
%% composite key column hold NULL, and then (1, NULL) is not unique.
-spec create_table(binary(), [#kura_column{}], [name()] | undefined) -> operation().
create_table(Table, Cols, undefined) ->
    create_table(Table, Cols, key_columns(Cols));
create_table(Table, Cols, Key) ->
    case Key of
        [_, _ | _] = Key ->
            {create_table, Table, [unkeyed_not_null(C) || C <- Cols], [{primary_key, Key}]};
        _ ->
            {create_table, Table, Cols}
    end.

-spec unkeyed_not_null(#kura_column{}) -> #kura_column{}.
unkeyed_not_null(#kura_column{primary_key = true} = C) ->
    C#kura_column{primary_key = false, nullable = false};
unkeyed_not_null(C) ->
    C.

%% CREATE TABLE writes REFERENCES inline, so a new table is created once
%% every other new table it references exists. Tables that reference each
%% other have no such order and are refused: the cycle needs a foreign key
%% added after both tables exist, which is the author's call.
-spec create_order([binary()], col_state()) -> [binary()].
create_order([], _Cols) ->
    [];
create_order(Tables, Cols) ->
    case [T || T <- Tables, refs(T, Tables, Cols) =:= []] of
        [] -> error({kura_schema_diff, {reference_cycle, in_cycle(Tables, Cols)}});
        Ready -> Ready ++ create_order(Tables -- Ready, Cols)
    end.

%% A table can also sit between cycles, reached from one and reaching
%% another, without being in either.
-spec in_cycle([binary()], col_state()) -> [binary()].
in_cycle(Tables, Cols) ->
    [T || T <- Tables, lists:member(T, reachable(refs(T, Tables, Cols), [], Tables, Cols))].

-spec reachable([binary()], [binary()], [binary()], col_state()) -> [binary()].
reachable([], Seen, _Tables, _Cols) ->
    Seen;
reachable([T | Rest], Seen, Tables, Cols) ->
    case lists:member(T, Seen) of
        true -> reachable(Rest, Seen, Tables, Cols);
        false -> reachable(refs(T, Tables, Cols) ++ Rest, [T | Seen], Tables, Cols)
    end.

%% A table referencing itself is created in one statement, so that is no edge.
-spec refs(binary(), [binary()], col_state()) -> [binary()].
refs(Table, Tables, Cols) ->
    lists:usort([
        Ref
     || #kura_column{references = {Ref, _}} <- maps:get(Table, Cols),
        Ref =/= Table,
        lists:member(Ref, Tables)
    ]).

-doc """
The column a schema field is stored in, named by the field's `column` when
it has one and by the field's name otherwise.
""".
-spec field_to_column(#kura_field{}) -> #kura_column{}.
field_to_column(#kura_field{
    name = N, type = T, column = Col, nullable = Null, default = Def, primary_key = PK
}) ->
    ColName =
        case Col of
            undefined -> N;
            _ when is_binary(Col) -> Col
        end,
    #kura_column{name = ColName, type = T, nullable = Null, default = Def, primary_key = PK}.

enrich_with_associations(Mod, Columns) ->
    case erlang:function_exported(Mod, associations, 0) of
        false ->
            Columns;
        true ->
            Assocs = schema_associations(Mod),
            %% Validate every association, not just the ones that own a
            %% column: this is what turns an on_delete declared on a
            %% has_many into a named failure instead of a no-op.
            lists:foreach(fun(A) -> assoc_on_delete(Mod, A) end, Assocs),
            BelongsTo = [A || A <- Assocs, A#kura_assoc.type =:= belongs_to],
            lists:foldl(fun enrich_column/2, Columns, [{Mod, A} || A <- BelongsTo])
    end.

%% associations/0 is user code. Called bare it produces a raw rebar3
%% stacktrace instead of a message naming the schema that failed.
schema_associations(Mod) ->
    try
        Mod:associations()
    catch
        Class:Reason ->
            error({kura_schema_diff, {associations_failed, Mod, Class, Reason}})
    end.

enrich_column({Mod, Assoc}, Columns) ->
    Name = Assoc#kura_assoc.name,
    case kura_schema:assoc_fields(Assoc) of
        [] ->
            %% Every other malformation is named, so this one is too: a
            %% belongs_to with neither foreign_key nor ref fields has no
            %% column to hang its constraint on.
            error({kura_schema_diff, {assoc_key_undeclared, Mod, Name}});
        [FK] ->
            Target = resolve_target(Mod, Assoc),
            TargetKey = target_key(Mod, Name, Assoc, Target),
            Refs = {Target:table(), field_column(Target, TargetKey, TargetKey)},
            OnDelete = assoc_on_delete(Mod, Assoc),
            case field_column(Mod, FK, undefined) of
                undefined ->
                    error({kura_schema_diff, {assoc_key_not_a_field, Mod, Name, FK}});
                Column ->
                    enrich_fk_column(Column, Refs, OnDelete, Columns)
            end;
        _Composite ->
            %% A composite foreign key is a table-level constraint, which the
            %% generator does not emit yet. Say so rather than emit a partial
            %% one-column constraint that looks right.
            error({kura_schema_diff, {composite_assoc_unsupported, Mod, Name}})
    end.

%% kura_schema:key/1 is the schema's own key resolution: the key/0 callback
%% wins, primary_key = true fields are only the fallback. Rederiving it here
%% missed key/0 entirely and truncated a composite key to its first column,
%% which generated a foreign key pointing at one half of a two-column key.
target_key(Mod, Name, Assoc, Target) ->
    case declared_target_key(Assoc, Target) of
        [Col] ->
            Col;
        [] ->
            error({kura_schema_diff, {assoc_target_no_key, Mod, Name, Target}});
        Cols ->
            error({kura_schema_diff, {composite_target_key, Mod, Name, Target, Cols}})
    end.

declared_target_key(Assoc, Target) ->
    case kura_schema:assoc_target_key(Assoc) of
        undefined -> declared_key(Target);
        Cols -> Cols
    end.

%% kura_schema caches a key for the life of the VM, and a schema reloaded
%% in a rebar3 shell would otherwise keep the key its old code declared.
-spec declared_key(module()) -> [atom()].
declared_key(Mod) ->
    ok = kura_schema:forget(Mod),
    try
        kura_schema:key(Mod)
    catch
        error:{no_primary_key, Mod} -> []
    end.

%% An association names fields, and the constraint is on the columns they are
%% stored in. A target key that is no field of the target is left as it was
%% written: it then names a column the schema does not declare.
-spec field_column(module(), atom(), atom() | undefined) -> name() | undefined.
field_column(Mod, Name, Otherwise) ->
    case [F || #kura_field{name = N, virtual = false} = F <- Mod:fields(), N =:= Name] of
        [Field | _] -> (field_to_column(Field))#kura_column.name;
        [] -> Otherwise
    end.

-spec enrich_fk_column(
    name(), {binary(), name()}, kura_schema:on_delete() | undefined, [#kura_column{}]
) -> [#kura_column{}].
enrich_fk_column(FK, Refs, OnDelete, Columns) ->
    [
        case C#kura_column.name of
            FK when C#kura_column.references =:= undefined ->
                C#kura_column{references = Refs, on_delete = OnDelete};
            _ ->
                C
        end
     || C <- Columns
    ].

%% An association whose target cannot be resolved used to be swallowed by a
%% blanket catch, so the foreign key was silently dropped from the generated
%% migration and the schema and the database disagreed forever.
resolve_target(Mod, Assoc) ->
    Name = Assoc#kura_assoc.name,
    case kura_schema:assoc_target(Assoc) of
        undefined ->
            error({kura_schema_diff, {assoc_target_undeclared, Mod, Name}});
        Target ->
            case code:ensure_loaded(Target) of
                {error, Reason} ->
                    error(
                        {kura_schema_diff, {assoc_target_not_loadable, Mod, Name, Target, Reason}}
                    );
                {module, Target} ->
                    ok = ensure_schema_module(Mod, Name, Target),
                    Target
            end
    end.

assoc_on_delete(Mod, Assoc) ->
    try
        kura_schema:assoc_on_delete(Assoc)
    catch
        error:{invalid_on_delete, Name, Action} ->
            error({kura_schema_diff, {invalid_on_delete, Mod, Name, Action}});
        error:{on_delete_not_owned, Name, Type} ->
            error({kura_schema_diff, {on_delete_not_owned, Mod, Name, Type}})
    end.

ensure_schema_module(Mod, Name, Target) ->
    Exported =
        erlang:function_exported(Target, table, 0) andalso
            erlang:function_exported(Target, fields, 0),
    case Exported of
        true ->
            ok;
        false ->
            error({kura_schema_diff, {assoc_target_not_a_schema, Mod, Name, Target}})
    end.

-doc """
Explains the `Reason` of a `{kura_schema_diff, Reason}` error, or of a schema
`unsupported_schemas/1` lists.

```erlang
1> lists:flatten(kura_schema_diff:format_error({assoc_target_undeclared, blog_post, author})).
"blog_post: association 'author' declares neither schema nor ref target, so its foreign key cannot be generated"
```
""".
-spec format_error(term()) -> iolist().
format_error({assoc_target_undeclared, Mod, Name}) ->
    io_lib:format(
        "~s: association '~s' declares neither schema nor ref target, so its "
        "foreign key cannot be generated",
        [Mod, Name]
    );
format_error({assoc_target_not_loadable, Mod, Name, Target, Reason}) ->
    io_lib:format(
        "~s: association '~s' targets ~s, which could not be loaded (~p). If it "
        "lives in a dependency, check that the dependency is built",
        [Mod, Name, Target, Reason]
    );
format_error({assoc_target_not_a_schema, Mod, Name, Target}) ->
    io_lib:format(
        "~s: association '~s' targets ~s, which does not export table/0 and fields/0",
        [Mod, Name, Target]
    );
format_error({assoc_key_undeclared, Mod, Name}) ->
    io_lib:format(
        "~s: association '~s' declares neither foreign_key nor ref fields, so "
        "there is no column to attach its foreign key to",
        [Mod, Name]
    );
format_error({assoc_target_no_key, Mod, Name, Target}) ->
    io_lib:format(
        "~s: association '~s' targets ~s, which declares no primary key, so "
        "there is nothing for the foreign key to reference",
        [Mod, Name, Target]
    );
format_error({composite_target_key, Mod, Name, Target, Cols}) ->
    io_lib:format(
        "~s: association '~s' targets ~s, whose primary key is composite (~s). "
        "A single-column foreign key cannot reference it, so declare the "
        "constraint in a hand-written migration",
        [Mod, Name, Target, format_atoms(Cols)]
    );
format_error({associations_failed, Mod, Class, Reason}) ->
    io_lib:format("~s: associations/0 raised ~s:~p", [Mod, Class, Reason]);
format_error({embeds_failed, Mod, Class, Reason}) ->
    io_lib:format("~s: embeds/0 raised ~s:~p", [Mod, Class, Reason]);
format_error({fk_on_update_not_owned, Table, Col, OnUpdate}) when is_atom(OnUpdate) ->
    io_lib:format(
        "table \"~s\": the foreign key on '~s' changed, but the existing "
        "constraint carries ON UPDATE ~s, which no schema can declare. "
        "Regenerating the constraint would silently drop that clause, so "
        "write this change as a hand-written migration",
        [Table, Col, string:uppercase(atom_to_list(OnUpdate))]
    );
format_error({default_not_json, Table, Col}) ->
    io_lib:format(
        "table \"~ts\": the default of '~ts' is a map or list that is not JSON, so it "
        "cannot be written as a jsonb literal",
        [Table, Col]
    );
format_error({fk_not_owned, Table, Col}) ->
    io_lib:format(
        "table \"~s\": the foreign key on '~s' changed, but the existing "
        "constraint was written by hand with clauses kura cannot express. "
        "Regenerating it would silently drop them, so write this change as a "
        "hand-written migration",
        [Table, Col]
    );
format_error({primary_key_changed, Table, Col, Joins, Constraint}) when
    is_binary(Table), is_atom(Col) orelse is_binary(Col), is_boolean(Joins), is_binary(Constraint)
->
    AlterTable = <<"ALTER TABLE ", (quote(Table))/binary>>,
    io_lib:format(
        "table \"~s\": the schema ~s, but the generator does not change a "
        "primary key: dropping the old one fails while a foreign key depends "
        "on it. Write this change as a hand-written migration, which replay "
        "reads. On PostgreSQL: {execute, ~s} then {execute, ~s}. "
        "On SQLite, which cannot alter a key, rebuild the table: create_table/4 "
        "a copy with {primary_key, [...]}, copy the rows with an execute, "
        "drop_table the original, create_table/4 it again and copy the rows "
        "back, then drop_table the copy",
        [
            Table,
            key_change(Joins, Col),
            sigil(<<AlterTable/binary, " DROP CONSTRAINT ", (quote(Constraint))/binary>>),
            sigil(<<AlterTable/binary, " ADD PRIMARY KEY (...)">>)
        ]
    );
format_error({key_unknown_field, Mod, Name}) ->
    io_lib:format("~s: key/0 names '~s', which is not a field of ~s", [Mod, Name, Mod]);
format_error({reference_cycle, Tables}) when is_list(Tables) ->
    io_lib:format(
        "new tables ~s reference each other, so no order of CREATE TABLE "
        "can declare all their foreign keys inline. Create them in a "
        "hand-written migration that adds one of the foreign keys after both "
        "tables exist",
        [lists:join(", ", [[$", T, $"] || T <- Tables, is_binary(T)])]
    );
format_error({assoc_key_not_a_field, Mod, Name, FK}) ->
    io_lib:format(
        "~s: association '~s' names foreign key '~s', which is not a field on ~s",
        [Mod, Name, FK, Mod]
    );
format_error({index_unknown_column, Mod, Col}) ->
    io_lib:format(
        "~s: indexes/0 names column '~s', which is not a column of ~s",
        [Mod, Col, Mod]
    );
format_error({invalid_index_name, Mod, Name}) ->
    io_lib:format(
        "~s: indexes/0 declares index name ~0p, which is not a binary of 1 to 63 bytes",
        [Mod, Name]
    );
format_error({duplicate_index_name, Mod, Name}) ->
    io_lib:format(
        "~s: indexes/0 declares index name ~0p, which another index already takes",
        [Mod, Name]
    );
format_error({composite_assoc_unsupported, Mod, Name}) ->
    io_lib:format(
        "~s: association '~s' has a composite foreign key; the generator cannot "
        "emit a composite constraint, so write the migration by hand",
        [Mod, Name]
    );
format_error({invalid_on_delete, Mod, Name, Action}) ->
    io_lib:format(
        "~s: association '~s' declares on_delete = ~p; expected one of "
        "cascade, restrict, set_null, no_action",
        [Mod, Name, Action]
    );
format_error({on_delete_not_owned, Mod, Name, many_to_many}) ->
    %% There is no belongs_to on the other side of a many_to_many, and the
    %% foreign keys live on the join table, which this generator never emits.
    io_lib:format(
        "~s: association '~s' is a many_to_many and owns no foreign-key column. "
        "Its foreign keys belong to the join table, which the generator does "
        "not emit, so declare on_delete in that table's own migration",
        [Mod, Name]
    );
format_error({on_delete_not_owned, Mod, Name, Type}) ->
    io_lib:format(
        "~s: association '~s' is a ~s and owns no foreign-key column, so its "
        "on_delete would never reach the database. Declare it on the belongs_to "
        "on the other side",
        [Mod, Name, Type]
    );
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%% Escaped the way the migration renderer escapes, so the snippet pastes as
%% Erlang whatever the table and constraint are called.
-spec sigil(binary()) -> iodata().
sigil(Bin) ->
    [$~, $", binary:replace(Bin, [<<$\\>>, <<$">>], <<$\\>>, [global, {insert_replaced, 1}]), $"].

-spec key_change(boolean(), name()) -> iolist().
key_change(true, Col) -> io_lib:format("adds column '~ts' to the primary key", [Col]);
key_change(false, Col) -> io_lib:format("takes column '~ts' out of the primary key", [Col]).

format_atoms(Atoms) ->
    lists:join(", ", [atom_to_list(A) || A <- Atoms]).

%%% Internal

apply_ops([], State) ->
    State;
apply_ops([{create_table, Name, Cols} | Rest], #{columns := ColState} = State) ->
    Created = ColState#{Name => Cols},
    apply_ops(Rest, State#{columns => Created#{Name => [referencing(C, Created) || C <- Cols]}});
apply_ops([{create_table, Name, Cols, Constraints} | Rest], State) ->
    Keyed = with_primary_key(Cols, lists:append([Key || {primary_key, Key} <- Constraints])),
    State1 = apply_ops([{create_table, Name, Keyed}], State),
    apply_ops(Rest, note_constraints(Name, Constraints, State1));
apply_ops([{drop_table, Name} | Rest], #{columns := ColState, indexes := IdxState} = State) ->
    State1 = State#{
        columns => maps:remove(Name, ColState),
        indexes => maps:remove(Name, IdxState),
        pk_names => maps:remove(Name, maps:get(pk_names, State, #{}))
    },
    apply_ops(Rest, forget_fk_meta(fun({T, _}) -> T =/= Name end, State1));
apply_ops(
    [{alter_table, Name, Written} | Rest], #{columns := ColState, indexes := IdxState} = State
) ->
    Cols = maps:get(Name, ColState, []),
    AlterOps = as_replayed(Written, Name, ColState),
    NewCols = apply_alter_ops(AlterOps, Cols),
    NewIdxState =
        case IdxState of
            #{Name := Entries} -> IdxState#{Name => alter_indexes(AlterOps, Name, Entries)};
            #{} -> IdxState
        end,
    State1 = alter_fk_meta(AlterOps, Name, Cols, State),
    NewColState = retarget_references(AlterOps, Name, ColState#{Name => NewCols}),
    apply_ops(Rest, State1#{columns => NewColState, indexes => NewIdxState});
apply_ops([{create_index, Table, Columns, Opts} | Rest], #{indexes := IdxState} = State) ->
    TableIdx = maps:get(Table, IdxState, []),
    Entry = {replayed_columns(Columns, Table, State), Opts},
    apply_ops(Rest, State#{indexes => IdxState#{Table => TableIdx ++ [Entry]}});
apply_ops([{create_index, Name, Table, Columns, Opts} | Rest], #{indexes := IdxState} = State) ->
    TableIdx = maps:get(Table, IdxState, []),
    OptsMap = (proplist_to_map(Opts))#{name => built_index_name(Name)},
    Entry = {replayed_columns(Columns, Table, State), OptsMap},
    apply_ops(Rest, State#{indexes => IdxState#{Table => TableIdx ++ [Entry]}});
apply_ops([{drop_index, IdxName} | Rest], #{indexes := IdxState} = State) ->
    NewIdxState = maps:map(
        fun(Table, Entries) ->
            [E || E <- Entries, entry_name(Table, E) =/= built_index_name(IdxName)]
        end,
        IdxState
    ),
    apply_ops(Rest, State#{indexes => NewIdxState});
apply_ops([{execute, SQL} | Rest], State) ->
    apply_ops(Rest, replay_execute(SQL, State));
apply_ops([_Other | Rest], State) ->
    apply_ops(Rest, State).

%% kura writes an atom name into the SQL as its text.
built_index_name(Name) when is_atom(Name) -> atom_to_binary(Name);
built_index_name(Name) -> Name.

-spec with_primary_key([#kura_column{}], [name()]) -> [#kura_column{}].
with_primary_key(Cols, Key) ->
    Keyed = [text(Name) || Name <- Key],
    [
        case lists:member(text(C#kura_column.name), Keyed) of
            true -> C#kura_column{primary_key = true};
            false -> C
        end
     || C <- Cols
    ].

%% A migration may name a column by an atom in one operation and by a binary
%% in another. Replay keeps the name the column was created under, and every
%% later operation is read as naming it that way, so the state holds one
%% name for one column.
-spec as_replayed([alter_op()], binary(), col_state()) -> [alter_op()].
as_replayed([], _Table, _ColState) ->
    [];
as_replayed([Written | Rest], Table, ColState) ->
    Cols = maps:get(Table, ColState, []),
    Op =
        case Written of
            {add_column, #kura_column{} = C} -> {add_column, referencing(C, ColState)};
            {drop_column, Name} -> {drop_column, column_name(Name, Cols)};
            {rename_column, Old, New} -> {rename_column, column_name(Old, Cols), New};
            {modify_column, Name, Type} -> {modify_column, column_name(Name, Cols), Type};
            Other -> Other
        end,
    [Op | as_replayed(Rest, Table, ColState#{Table => apply_alter_ops([Op], Cols)})].

-spec referencing(#kura_column{}, col_state()) -> #kura_column{}.
referencing(#kura_column{references = {Table, Col}} = C, ColState) ->
    C#kura_column{references = {Table, column_name(Col, maps:get(Table, ColState, []))}};
referencing(C, _ColState) ->
    C.

replayed_columns(Columns, Table, #{columns := ColState}) when is_list(Columns) ->
    Cols = maps:get(Table, ColState, []),
    [column_name(Col, Cols) || Col <- Columns];
replayed_columns(Columns, _Table, _State) ->
    Columns.

%% The name `Cols` has for the column `Name` names, or `Name` when it has
%% none.
-spec column_name(dynamic(), [#kura_column{}]) -> dynamic().
column_name(Name, Cols) ->
    case find_column(Name, Cols) of
        {ok, Found} -> Found;
        error -> Name
    end.

-spec find_column(dynamic(), [#kura_column{}]) -> {ok, name()} | error.
find_column(Name, Cols) when is_atom(Name); is_binary(Name) ->
    Text = text(Name),
    case [N || #kura_column{name = N} <- Cols, text(N) =:= Text] of
        [Found | _] -> {ok, Found};
        [] -> error
    end;
find_column(_NotAName, _Cols) ->
    error.

%% The form two names are compared in.
-spec text(name()) -> binary().
text(Name) when is_atom(Name) -> atom_to_binary(Name, utf8);
text(Name) when is_binary(Name) -> Name.

%% The replayed state with each column named as the schemas name it, so the
%% diff compares one name with another as terms. The desired state is built
%% from one field list per table and has one name per column already.
-spec named_as(db_state(), col_state()) -> db_state().
named_as(#{columns := DbCols} = DbState, Desired) ->
    DbState#{
        columns =>
            #{
                Table => [
                    referencing(
                        C#kura_column{name = named(C#kura_column.name, Table, Desired)}, Desired
                    )
                 || C <- Cols
                ]
             || Table := Cols <- DbCols
            },
        indexes =>
            #{
                Table => [
                    {[named(Col, Table, Desired) || Col <- Cols], Opts}
                 || {Cols, Opts} <- normalize_indexes(Entries)
                ]
             || Table := Entries <- maps:get(indexes, DbState, #{})
            },
        fk_names =>
            #{
                {Table, named(Col, Table, Desired)} => Name
             || {Table, Col} := Name <- maps:get(fk_names, DbState, #{})
            },
        fk_unowned =>
            #{
                {Table, named(Col, Table, Desired)} => true
             || {Table, Col} := true <- maps:get(fk_unowned, DbState, #{})
            }
    }.

-spec named(dynamic(), binary(), col_state()) -> dynamic().
named(Name, Table, Desired) ->
    column_name(Name, maps:get(Table, Desired, [])).

%% A unique constraint is an index replay does not record, so a schema that
%% declares the same unique index sees drift that is not there; one note per
%% table names them all. A check constraint is nothing the diff compares, so
%% it would only add a warning to every run.
-spec note_constraints(binary(), [constraint()], db_state()) -> db_state().
note_constraints(Table, Constraints, State) ->
    case [[~"UNIQUE (", quoted_columns(Cols), ~")"] || {unique, Cols} <- Constraints] of
        [] ->
            State;
        Clauses ->
            Note = iolist_to_binary([
                ~"CREATE TABLE ", quote(Table), ~" (... ", lists:join(~", ", Clauses), ~")"
            ]),
            State#{unreplayed => maps:get(unreplayed, State, []) ++ [Note]}
    end.

-spec quoted_columns([name()]) -> iodata().
quoted_columns(Cols) ->
    lists:join(~", ", [quote(text(C)) || C <- Cols]).

%% Convert legacy flat map format to structured format
-spec ensure_structured(map()) -> db_state().
ensure_structured(#{columns := _} = State) -> State;
ensure_structured(FlatMap) -> #{columns => FlatMap, indexes => #{}}.

-spec index_name(binary(), [name()]) -> binary().
index_name(Table, Cols) ->
    ColsBin = lists:join(~"_", [text(C) || C <- Cols]),
    iolist_to_binary([Table, ~"_", ColsBin, ~"_index"]).

-spec index_name(binary(), [name()], map()) -> binary().
index_name(Table, Cols, Opts) ->
    case is_named(Opts) of
        true -> maps:get(name, Opts);
        false -> index_name(Table, Cols)
    end.

is_named(#{name := Name}) when is_binary(Name), Name =/= ~"" -> true;
is_named(_Opts) -> false.

-spec proplist_to_map([atom() | {atom(), term()}]) -> map().
proplist_to_map(Opts) ->
    maps:from_list(
        [{Flag, true} || Flag <- Opts, lists:member(Flag, [unique, concurrently])] ++
            [{K, V} || {K, V} <- Opts]
    ).

%% Postgres drops an index along with any column it covers or its WHERE
%% names. A column rename leaves the index's name as it was and rewrites its
%% predicate, which Postgres stores by column number rather than text.
%%
%% The WHERE text is matched as words, case-insensitively: a column name
%% that also appears inside a string literal in the predicate is a known
%% false positive.
alter_indexes([], _Table, Entries) ->
    Entries;
alter_indexes([{drop_column, Col} | Rest], Table, Entries) ->
    alter_indexes(Rest, Table, [E || E <- Entries, not index_uses(E, Col)]);
alter_indexes([{rename_column, Old, New} | Rest], Table, Entries) ->
    alter_indexes(Rest, Table, [rename_entry(Table, Old, New, E) || E <- Entries]);
alter_indexes([_Other | Rest], Table, Entries) ->
    alter_indexes(Rest, Table, Entries).

rename_entry(Table, Old, New, {Cols, Opts} = E) ->
    case index_uses(E, Old) of
        true ->
            Renamed = Opts#{name => entry_name(Table, E)},
            {[rename(C, Old, New) || C <- Cols], rename_in_where(Renamed, Old, New)};
        false ->
            E
    end.

rename_in_where(#{where := Where} = Opts, Old, New) when is_binary(Where) ->
    Opts#{
        where => re:replace(Where, column_word(Old), replacement(New), [global, {return, binary}])
    };
rename_in_where(Opts, _Old, _New) ->
    Opts.

%% `&` and `\` mean something in a re:replace replacement.
replacement(Col) ->
    binary:replace(text(Col), [<<$\\>>, <<$&>>], <<$\\>>, [global, {insert_replaced, 1}]).

index_uses({Cols, Opts}, Col) ->
    lists:member(Col, Cols) orelse
        case maps:get(where, Opts, undefined) of
            Where when is_binary(Where) ->
                re:run(Where, column_word(Col), [{capture, none}]) =:= match;
            _ ->
                false
        end.

column_word(Col) ->
    <<"(?i)", (word(text(Col)))/binary>>.

%% Postgres names an inline REFERENCES constraint after the column and keeps
%% that name across a rename, so a renamed column's constraint is recorded
%% under its old name.
alter_fk_meta([], _Table, _Cols, State) ->
    State;
alter_fk_meta([{drop_column, Col} = Op | Rest], Table, Cols, State) ->
    State1 = forget_fk_meta(fun(Key) -> Key =/= {Table, Col} end, State),
    alter_fk_meta(Rest, Table, apply_alter_ops([Op], Cols), State1);
alter_fk_meta([{rename_column, Old, New} = Op | Rest], Table, Cols, State) ->
    FkNames = maps:get(fk_names, State, #{}),
    State1 =
        case lists:keyfind(Old, #kura_column.name, Cols) of
            #kura_column{references = Refs} when Refs =/= undefined ->
                Name = fk_name(FkNames, Table, Old),
                Unowned = maps:is_key({Table, Old}, maps:get(fk_unowned, State, #{})),
                State0 = forget_fk_meta(fun(Key) -> Key =/= {Table, Old} end, State),
                S1 = put_fk_meta(fk_names, {Table, New}, name_if_custom(Table, New, Name), State0),
                put_fk_meta(fk_unowned, {Table, New}, Unowned, S1);
            _ ->
                State
        end,
    alter_fk_meta(Rest, Table, apply_alter_ops([Op], Cols), State1);
alter_fk_meta([Op | Rest], Table, Cols, State) ->
    alter_fk_meta(Rest, Table, apply_alter_ops([Op], Cols), State).

%% Postgres keeps a foreign key pointing at a column through its rename, so
%% every table's reference to the old name, the renamed table's own included,
%% follows it.
-spec retarget_references([alter_op()], binary(), col_state()) -> col_state().
retarget_references([], _Table, ColState) ->
    ColState;
retarget_references([{rename_column, Old, New} | Rest], Table, ColState) ->
    Retargeted = #{T => [retarget(C, Table, Old, New) || C <- Cols] || T := Cols <- ColState},
    retarget_references(Rest, Table, Retargeted);
retarget_references([_Op | Rest], Table, ColState) ->
    retarget_references(Rest, Table, ColState).

%% A reference written before its table existed keeps the name it was
%% written with, so the two are compared as text.
-spec retarget(#kura_column{}, binary(), name(), name()) -> #kura_column{}.
retarget(#kura_column{references = {Table, Ref}} = C, Table, Old, New) ->
    case text(Ref) =:= text(Old) of
        true -> C#kura_column{references = {Table, New}};
        false -> C
    end;
retarget(C, _Table, _Old, _New) ->
    C.

forget_fk_meta(Keep, State) ->
    State#{
        fk_names => maps:filter(fun(K, _) -> Keep(K) end, maps:get(fk_names, State, #{})),
        fk_unowned => maps:filter(fun(K, _) -> Keep(K) end, maps:get(fk_unowned, State, #{}))
    }.

rename(Old, Old, New) -> New;
rename(Col, _Old, _New) -> Col.

entry_name(Table, {Cols, Opts}) ->
    index_name(Table, Cols, Opts).

apply_alter_ops([], Cols) ->
    Cols;
apply_alter_ops([{add_column, Col} | Rest], Cols) ->
    apply_alter_ops(Rest, Cols ++ [Col]);
apply_alter_ops([{drop_column, Name} | Rest], Cols) ->
    apply_alter_ops(Rest, [C || C <- Cols, C#kura_column.name =/= Name]);
apply_alter_ops([{rename_column, Old, New} | Rest], Cols) ->
    NewCols = [
        case C#kura_column.name of
            Old -> C#kura_column{name = New};
            _ -> C
        end
     || C <- Cols
    ],
    apply_alter_ops(Rest, NewCols);
apply_alter_ops([{modify_column, Name, Type} | Rest], Cols) ->
    NewCols = [
        case C#kura_column.name of
            Name -> C#kura_column{type = Type};
            _ -> C
        end
     || C <- Cols
    ],
    apply_alter_ops(Rest, NewCols);
apply_alter_ops([_Other | Rest], Cols) ->
    apply_alter_ops(Rest, Cols).

diff_indexes(Table, DbIndexes, DesiredIndexes) ->
    Desired = lists:enumerate(normalize_indexes(DesiredIndexes)),
    {Named, Unnamed} = lists:partition(fun({_, {_, Opts}}) -> is_named(Opts) end, Desired),
    Reserved = [index_name(Table, Cols, Opts) || {_, {Cols, Opts}} <- Named],
    {New, Dropped} = match_indexes(
        Table, Reserved, Named ++ Unnamed, normalize_indexes(DbIndexes), []
    ),
    Created = [E || {_, E} <- lists:sort(New)],
    CreateUp = [create_index_op(Table, E) || E <- Created],
    CreateDown = [{drop_index, entry_name(Table, E)} || E <- Created],
    DropUp = [{drop_index, entry_name(Table, E)} || E <- Dropped],
    DropDown = [create_index_op(Table, E) || E <- Dropped],
    {CreateUp ++ DropUp, CreateDown ++ DropDown}.

%% A declared name matches only the index of that name. Without one, the
%% index under the generated name is taken first, then any alike whose name
%% no declaration claims: a column rename keeps the old name, and so does a
%% migration that named it. `concurrently` is how an index is built, not
%% part of what it is, so it is not compared.
match_indexes(_Table, _Reserved, [], Db, New) ->
    {New, Db};
match_indexes(Table, Reserved, [{_, {Cols, Opts}} = Wanted | Rest], Db, New) ->
    Shape = index_shape(Opts),
    Alike = [E || {C, O} = E <- Db, C =:= Cols, index_shape(O) =:= Shape],
    Name = index_name(Table, Cols, Opts),
    Named = [E || E <- Alike, entry_name(Table, E) =:= Name],
    Spare = [E || not is_named(Opts), E <- Alike, not lists:member(entry_name(Table, E), Reserved)],
    case Named ++ Spare of
        [E | _] -> match_indexes(Table, Reserved, Rest, Db -- [E], New);
        [] -> match_indexes(Table, Reserved, Rest, Db, [Wanted | New])
    end.

index_shape(Opts) ->
    maps:without([concurrently], index_opts(Opts)).

index_opts(Opts) ->
    Unset = [Flag || Flag := false <- maps:with([unique, concurrently], Opts)],
    maps:without([name | Unset], Opts).

%% The 5-tuple names an index on kura without Taure/kura#212 too, and builds
%% it concurrently from kura 2.25.0. Only the map form takes using, opclass
%% and with.
create_index_op(Table, {Cols, Opts}) ->
    Emit = index_opts(Opts),
    Name = index_name(Table, Cols, Opts),
    MapOnly = maps:without([unique, where, concurrently], Emit),
    case {Name =:= index_name(Table, Cols), map_size(MapOnly)} of
        {true, _} -> {create_index, Table, Cols, Emit};
        {false, 0} -> {create_index, Name, Table, Cols, opts_to_proplist(Emit)};
        {false, _} -> {create_index, Table, Cols, Emit#{name => Name}}
    end.

opts_to_proplist(Opts) ->
    [Flag || Flag <- [unique, concurrently], maps:get(Flag, Opts, false) =:= true] ++
        [{where, Where} || #{where := Where} <- [Opts]].

is_drop_index({drop_index, _}) -> true;
is_drop_index(_Op) -> false.

normalize_indexes(Indexes) ->
    %% Don't sort Cols: column order is part of the index identity.
    %% B-tree indexes on (a, b) and (b, a) serve different query patterns
    %% and produce different generated index names, so reordering would
    %% silently mask a real schema change. Normalize options only.
    [{Cols, normalize_opts(Opts)} || {Cols, Opts} <- Indexes].

normalize_opts(Opts) when is_map(Opts) ->
    Opts;
normalize_opts(Opts) when is_list(Opts) ->
    proplist_to_map(Opts).

diff_columns(Table, DbCols, DesiredCols, FkMeta) ->
    DbMap = col_map(DbCols),
    DesiredMap = col_map(DesiredCols),
    DbNames = maps:keys(DbMap),
    DesiredNames = maps:keys(DesiredMap),

    %% Added columns
    Added = by_text(DesiredNames -- DbNames),
    AddUp = [{add_column, maps:get(N, DesiredMap)} || N <- Added],
    AddDown = [{drop_column, N} || N <- Added],

    %% Dropped columns
    Dropped = by_text(DbNames -- DesiredNames),
    DropUp = [{drop_column, N} || N <- Dropped],
    DropDown = [{add_column, maps:get(N, DbMap)} || N <- Dropped],

    %% Changes on existing columns (type, nullable, default)
    Common = DesiredNames -- Added,
    {ModUp, ModDown, ExecUp, ExecDown} = lists:foldl(
        fun(Name, {MU, MD, EU, ED}) ->
            DbCol = maps:get(Name, DbMap),
            DesCol = maps:get(Name, DesiredMap),
            %% Type changes
            {MU2, MD2} =
                case types_equal(DbCol#kura_column.type, DesCol#kura_column.type) of
                    true ->
                        {MU, MD};
                    false ->
                        {
                            MU ++ [{modify_column, Name, DesCol#kura_column.type}],
                            [{modify_column, Name, DbCol#kura_column.type} | MD]
                        }
                end,
            ColBin = text(Name),
            %% Nullable changes
            {EU2, ED2} =
                case nullable_changed(DbCol, DesCol) of
                    false ->
                        {EU, ED};
                    true ->
                        case is_nullable(DesCol) of
                            true ->
                                {
                                    EU ++
                                        [
                                            {execute, <<
                                                (alter_column(Table, ColBin))/binary,
                                                " DROP NOT NULL"
                                            >>}
                                        ],
                                    [
                                        {execute, <<
                                            (alter_column(Table, ColBin))/binary,
                                            " SET NOT NULL"
                                        >>}
                                        | ED
                                    ]
                                };
                            false ->
                                {
                                    EU ++
                                        [
                                            {execute, <<
                                                (alter_column(Table, ColBin))/binary,
                                                " SET NOT NULL"
                                            >>}
                                        ],
                                    [
                                        {execute, <<
                                            (alter_column(Table, ColBin))/binary,
                                            " DROP NOT NULL"
                                        >>}
                                        | ED
                                    ]
                                }
                        end
                end,
            %% Default changes
            {EU3, ED3} =
                case same_default(DbCol#kura_column.default, DesCol#kura_column.default) of
                    true ->
                        {EU2, ED2};
                    false ->
                        UpDef = default_sql(Table, ColBin, DesCol#kura_column.default),
                        DownDef = default_sql(Table, ColBin, DbCol#kura_column.default),
                        {EU2 ++ [{execute, UpDef}], [{execute, DownDef} | ED2]}
                end,
            %% Foreign key changes
            {FkUp, FkDown} = fk_ops(Table, Name, DbCol, DesCol, FkMeta),
            {MU2, MD2, EU3 ++ FkUp, FkDown ++ ED3}
        end,
        {[], [], [], []},
        by_text(Common)
    ),

    {
        AddUp ++ DropUp ++ ModUp,
        ModDown ++ lists:reverse(DropDown, lists:reverse(AddDown)),
        ExecUp,
        ExecDown
    }.

%% An association edited on a table that already exists reaches the diff as a
%% changed `references`/`on_delete` on a column both sides already have. There
%% is no alter_op for a constraint, so it lowers to explicit SQL, and both
%% directions drop the old constraint before adding the new one: no dialect
%% kura targets can change a referential action in place.
%%
%% The constraint keeps the name it was created under, which a hand-written
%% migration or a column rename may have made something other than the
%% generated one, so a regeneration re-adds it under that name. A constraint
%% whose clauses replay could not all read is left alone while the schema
%% agrees with what it could.
fk_ops(Table, Name, DbCol, DesCol, {FkNames, Unowned}) ->
    DbFk = {referenced(DbCol), DbCol#kura_column.on_delete},
    DesFk = {referenced(DesCol), DesCol#kura_column.on_delete},
    case DbFk =:= DesFk of
        true ->
            {[], []};
        false ->
            ok = assert_fk_regenerable(Table, Name, DbCol, maps:is_key({Table, Name}, Unowned)),
            DbName = fk_name(FkNames, Table, Name),
            {
                fk_transition(Table, Name, {DbCol, DbName}, {DesCol, DbName}),
                fk_transition(Table, Name, {DesCol, DbName}, {DbCol, DbName})
            }
    end.

%% The referenced table may be one no schema here declares, so its column
%% has no name to share and is compared as text.
referenced(#kura_column{references = {Table, Col}}) when is_atom(Col); is_binary(Col) ->
    {Table, text(Col)};
referenced(#kura_column{references = Refs}) ->
    Refs.

%% ON UPDATE can only come from a hand-written migration - no schema can
%% declare it - so regenerating the constraint from the schema would drop it.
assert_fk_regenerable(Table, Name, #kura_column{references = Refs}, true) when
    Refs =/= undefined
->
    error({kura_schema_diff, {fk_not_owned, Table, Name}});
assert_fk_regenerable(Table, Name, #kura_column{references = Refs, on_update = OnUpdate}, _) when
    Refs =/= undefined, OnUpdate =/= undefined
->
    error({kura_schema_diff, {fk_on_update_not_owned, Table, Name, OnUpdate}});
assert_fk_regenerable(_Table, _Name, _DbCol, _Unowned) ->
    ok.

fk_transition(Table, Name, {From, FromName}, {To, ToName}) ->
    Drop =
        case From#kura_column.references of
            undefined -> [];
            _ -> [{execute, drop_fk_sql(Table, FromName)}]
        end,
    Add =
        case To#kura_column.references of
            undefined -> [];
            Refs -> [{execute, add_fk_sql(Table, Name, ToName, Refs, To#kura_column.on_delete)}]
        end,
    Drop ++ Add.

%% PostgreSQL's own name for the constraint an inline REFERENCES creates, so a
%% DROP here finds the one create_table/add_column generated.
-spec fk_constraint_name(binary(), name()) -> binary().
fk_constraint_name(Table, Col) ->
    iolist_to_binary([Table, ~"_", text(Col), ~"_fkey"]).

drop_fk_sql(Table, Constraint) ->
    iolist_to_binary([
        ~"ALTER TABLE ",
        quote(Table),
        ~" DROP CONSTRAINT ",
        quote(Constraint)
    ]).

add_fk_sql(Table, Col, Constraint, {RefTable, RefCol}, OnDelete) ->
    iolist_to_binary([
        ~"ALTER TABLE ",
        quote(Table),
        ~" ADD CONSTRAINT ",
        quote(Constraint),
        ~" FOREIGN KEY (",
        quote(text(Col)),
        ~") REFERENCES ",
        quote(RefTable),
        ~" (",
        quote(text(RefCol)),
        ~")",
        on_delete_clause(OnDelete)
    ]).

on_delete_clause(undefined) -> <<>>;
on_delete_clause(cascade) -> ~" ON DELETE CASCADE";
on_delete_clause(restrict) -> ~" ON DELETE RESTRICT";
on_delete_clause(set_null) -> ~" ON DELETE SET NULL";
on_delete_clause(no_action) -> ~" ON DELETE NO ACTION".

-spec quote(binary()) -> binary().
quote(Bin) ->
    Escaped = binary:replace(Bin, <<"\"">>, <<"\"\"">>, [global]),
    <<"\"", Escaped/binary, "\"">>.

%% A default is DDL text, not a bind parameter, so an embedded quote has to
%% be doubled or it closes the literal early.
-spec quote_literal(binary()) -> binary().
quote_literal(Bin) ->
    Escaped = binary:replace(Bin, <<"'">>, <<"''">>, [global]),
    <<"'", Escaped/binary, "'">>.

default_sql(Table, ColBin, undefined) ->
    <<(alter_column(Table, ColBin))/binary, " DROP DEFAULT">>;
default_sql(Table, ColBin, Val) ->
    ValBin =
        try
            format_default(Val)
        catch
            error:_ -> error({kura_schema_diff, {default_not_json, Table, ColBin}})
        end,
    <<(alter_column(Table, ColBin))/binary, " SET DEFAULT ", ValBin/binary>>.

-spec alter_column(binary(), binary()) -> binary().
alter_column(Table, ColBin) ->
    <<"ALTER TABLE ", (quote(Table))/binary, " ALTER COLUMN ", (quote(ColBin))/binary>>.

format_default(true) -> <<"true">>;
format_default(false) -> <<"false">>;
format_default(V) when is_integer(V) -> integer_to_binary(V);
format_default(V) when is_float(V) -> float_to_binary(V, [{decimals, 10}, compact]);
format_default(V) when is_binary(V) -> quote_literal(V);
format_default(V) when is_atom(V) -> quote_literal(atom_to_binary(V));
format_default(V) when is_map(V); is_list(V) -> jsonb_literal(V);
format_default(V) -> list_to_binary(io_lib:format("~p", [V])).

%% As kura writes a map or list default in a create_table. json:encode/1
%% raises on any part of it that is not JSON.
-spec jsonb_literal(dynamic()) -> binary().
jsonb_literal(V) ->
    <<(quote_literal(iolist_to_binary(json:encode(V))))/binary, "::jsonb">>.

%% A jsonb default replayed from SQL comes back with binary keys, so a
%% schema's map with atom keys is the same default when its JSON is.
same_default(A, A) ->
    true;
same_default(A, B) when (is_map(A) orelse is_list(A)), (is_map(B) orelse is_list(B)) ->
    case as_json(A) of
        error -> false;
        Json -> Json =:= as_json(B)
    end;
same_default(A, B) when is_atom(A), not is_boolean(A), is_binary(B) ->
    atom_to_binary(A) =:= B;
same_default(A, B) when is_binary(A), is_atom(B), not is_boolean(B) ->
    atom_to_binary(B) =:= A;
same_default(_A, _B) ->
    false.

-spec as_json(dynamic()) -> dynamic().
as_json(V) ->
    try
        json:decode(iolist_to_binary(json:encode(V)))
    catch
        error:_ -> error
    end.

types_equal({enum, _}, {enum, _}) -> true;
types_equal(A, B) -> A =:= B.

%% A primary key is NOT NULL whether or not the column says so, on PostgreSQL
%% and MySQL; SQLite lets a non-INTEGER primary key hold NULL, but the
%% ALTER COLUMN this guards cannot run there anyway.
is_nullable(#kura_column{primary_key = true}) -> false;
is_nullable(#kura_column{nullable = Nullable}) -> Nullable.

nullable_changed(DbCol, DesCol) ->
    is_nullable(DbCol) =/= is_nullable(DesCol).

%% A primary key change is refused rather than generated, whether a column
%% joins or leaves the key or a key column is added or dropped. Dropping the
%% old key fails while another table's foreign key depends on it, adding a
%% PRIMARY KEY column to a keyed table fails outright, and only the author
%% knows which dependent constraints to move first. Replay reads the
%% hand-written migration that does it, so the refusal clears once it exists.
-spec assert_primary_key_kept(binary(), [#kura_column{}], [#kura_column{}], #{
    binary() => binary()
}) -> ok.
assert_primary_key_kept(Table, DbCols, DesiredCols, PkNames) ->
    DbKey = key_columns(DbCols),
    DesiredKey = key_columns(DesiredCols),
    case (DbKey -- DesiredKey) ++ (DesiredKey -- DbKey) of
        [] ->
            ok;
        [Col | _] ->
            Name = maps:get(Table, PkNames, default_pk_name(Table)),
            Joins = lists:member(Col, DesiredKey),
            error({kura_schema_diff, {primary_key_changed, Table, Col, Joins, Name}})
    end.

-spec key_columns([#kura_column{}]) -> [name()].
key_columns(Cols) ->
    [C#kura_column.name || C <- Cols, C#kura_column.primary_key].

col_map(Cols) ->
    #{C#kura_column.name => C || C <- Cols}.

%% In the order of their text, which is the order atoms sort in.
-spec by_text([name()]) -> [name()].
by_text(Names) ->
    [Name || {_Text, Name} <- lists:sort([{text(Name), Name} || Name <- Names])].

replay_execute(SQL, State) ->
    Stmt = statement(SQL),
    case binary:match(unquoted(Stmt), ~";") of
        nomatch ->
            case replay_statement(Stmt, State) of
                {ok, NewState} -> NewState;
                nomatch -> note_unreplayed(SQL, Stmt, State)
            end;
        _ ->
            note_unreplayed(SQL, Stmt, State)
    end.

%% Trimmed in Erlang rather than by the patterns, whose lazy tail and
%% optional terminator backtracked polynomially on long whitespace runs.
statement(SQL) ->
    string:trim(string:trim(string:trim(SQL), trailing, ";"), trailing).

%% A `;` or a DDL verb inside a literal or a quoted identifier is not one.
unquoted(Stmt) ->
    re:replace(Stmt, ~"'(?:[^']++|'')*+'|\"(?:[^\"]++|\"\")*+\"", ~"", [global, {return, binary}]).

replay_statement(Stmt, State) ->
    case captures(Stmt, ?ALTER_COLUMN_RE, 5) of
        {match, [TableQ, TableB, ColQ, ColB, Action]} ->
            replay_alter_column(ident(TableQ, TableB), ident(ColQ, ColB), Action, State);
        nomatch ->
            replay_fk_add(Stmt, State)
    end.

replay_alter_column(Table, Col, Action, State) ->
    case {existing_column(Table, Col, State), parse_action(Action)} of
        {{ok, Column}, {ok, Parsed}} -> {ok, update_col(Table, Column, Parsed, State)};
        _ -> nomatch
    end.

replay_fk_add(Stmt, State) ->
    case captures(Stmt, ?ADD_FK_RE, 11) of
        {match, [TQ, TB, NQ, NB, CQ, CB, RTQ, RTB, RCQ, RCB, Tail]} ->
            Table = ident(TQ, TB),
            case existing_column(Table, ident(CQ, CB), State) of
                {ok, Col} ->
                    RefTable = ident(RTQ, RTB),
                    Refs = {RefTable, replayed_column(RefTable, ident(RCQ, RCB), State)},
                    Name = constraint_name(Table, Col, ident(NQ, NB)),
                    {ok, add_fk(Table, Col, Refs, Name, parse_fk_actions(Tail), State)};
                error ->
                    nomatch
            end;
        nomatch ->
            replay_pk_add(Stmt, State)
    end.

-spec replay_pk_add(binary(), db_state()) -> {ok, db_state()} | nomatch.
replay_pk_add(Stmt, State) ->
    case captures(Stmt, ?ADD_PK_RE, 5) of
        {match, [TQ, TB, NQ, NB, ColList]} ->
            Table = ident(TQ, TB),
            case existing_columns(Table, ident_list(ColList), State) of
                {ok, Cols} -> {ok, add_pk(Table, Cols, ident(NQ, NB), State)};
                error -> nomatch
            end;
        nomatch ->
            replay_constraint_drop(Stmt, State)
    end.

-spec replay_constraint_drop(binary(), db_state()) -> {ok, db_state()} | nomatch.
replay_constraint_drop(Stmt, State) ->
    case captures(Stmt, ?DROP_CONSTRAINT_RE, 4) of
        {match, [TQ, TB, NQ, NB]} -> drop_constraint(ident(TQ, TB), ident(NQ, NB), State);
        nomatch -> replay_create_extension(Stmt, State)
    end.

-spec replay_create_extension(binary(), db_state()) -> {ok, db_state()} | nomatch.
replay_create_extension(Stmt, State) ->
    case captures(Stmt, ?CREATE_EXTENSION_RE, 2) of
        {match, [Q, B]} ->
            Known = maps:get(extensions, State, #{}),
            {ok, State#{extensions => Known#{ident(Q, B) => true}}};
        nomatch ->
            nomatch
    end.

-spec drop_constraint(binary(), binary(), db_state()) -> {ok, db_state()} | nomatch.
drop_constraint(Table, Constraint, State) ->
    case drop_fk(Table, Constraint, State) of
        {ok, State1} -> {ok, State1};
        nomatch -> drop_pk(Table, Constraint, State)
    end.

-spec ident_list(binary()) -> [binary()] | error.
ident_list(Bin) ->
    case captures(Bin, ?IDENT_LIST_RE, 3) of
        {match, [Q, B, <<>>]} -> [ident(Q, B)];
        {match, [Q, B, Rest]} -> more_idents(ident(Q, B), ident_list(Rest));
        nomatch -> error
    end.

-spec more_idents(binary(), [binary()] | error) -> [binary()] | error.
more_idents(_Ident, error) -> error;
more_idents(Ident, Idents) -> [Ident | Idents].

-spec existing_columns(binary(), [binary()] | error, db_state()) -> {ok, [name()]} | error.
existing_columns(_Table, error, _State) ->
    error;
existing_columns(Table, Cols, State) ->
    Found = [Name || Col <- Cols, {ok, Name} <- [existing_column(Table, Col, State)]],
    case length(Found) =:= length(Cols) of
        true -> {ok, Found};
        false -> error
    end.

-spec pk_name(binary(), db_state()) -> binary().
pk_name(Table, State) ->
    maps:get(Table, maps:get(pk_names, State, #{}), default_pk_name(Table)).

%% PostgreSQL's own name for an unnamed primary key constraint. An identifier
%% holds at most 63 bytes, so the table part is cut to fit the suffix, and
%% never inside a UTF-8 character.
-spec default_pk_name(binary()) -> binary().
default_pk_name(Table) ->
    <<(clip(Table, 58))/binary, "_pkey">>.

-spec clip(binary(), non_neg_integer()) -> binary().
clip(Bin, Max) when byte_size(Bin) =< Max ->
    Bin;
clip(_Bin, 0) ->
    <<>>;
clip(Bin, Max) ->
    case binary:at(Bin, Max) of
        Continuation when Continuation band 16#C0 =:= 16#80 -> clip(Bin, Max - 1);
        _ -> binary:part(Bin, 0, Max)
    end.

-spec add_pk(binary(), [name()], binary(), db_state()) -> db_state().
add_pk(Table, Key, Name, #{columns := ColState} = State) ->
    PkNames = maps:get(pk_names, State, #{}),
    State1 =
        case Name of
            <<>> -> State#{pk_names => maps:remove(Table, PkNames)};
            _ -> State#{pk_names => PkNames#{Table => Name}}
        end,
    State1#{columns => ColState#{Table => with_primary_key(maps:get(Table, ColState), Key)}}.

%% The key's columns stay NOT NULL after the constraint goes.
-spec drop_pk(binary(), binary(), db_state()) -> {ok, db_state()} | nomatch.
drop_pk(Table, Constraint, #{columns := ColState} = State) ->
    Cols = maps:get(Table, ColState, []),
    Keyed = lists:keymember(true, #kura_column.primary_key, Cols),
    case Keyed andalso pk_name(Table, State) =:= Constraint of
        true ->
            Unkeyed = [unkey(C) || C <- Cols],
            PkNames = maps:remove(Table, maps:get(pk_names, State, #{})),
            {ok, State#{columns => ColState#{Table => Unkeyed}, pk_names => PkNames}};
        false ->
            nomatch
    end.

-spec unkey(#kura_column{}) -> #kura_column{}.
unkey(#kura_column{primary_key = true} = C) ->
    C#kura_column{primary_key = false, nullable = false};
unkey(C) ->
    C.

%% Every group is asked for by number: PCRE leaves unset trailing groups out
%% of an all_but_first capture, and an identifier's unused form is unset.
captures(Stmt, Pattern, Groups) ->
    re:run(Stmt, Pattern, [{capture, lists:seq(1, Groups), binary}]).

ident(<<>>, Bare) -> string:lowercase(Bare);
ident(Quoted, _Bare) -> unquote(Quoted).

unquote(Ident) ->
    binary:replace(Ident, ~"\"\"", ~"\"", [global]).

%% A statement names a column by its text. It is about a column of the
%% state when one has that text, under the name the state has for it.
-spec existing_column(binary(), binary(), db_state()) -> {ok, name()} | error.
existing_column(Table, Col, #{columns := ColState}) ->
    find_column(Col, maps:get(Table, ColState, [])).

%% A referenced column the state does not have is named by the atom of its
%% text when there is one, as an operation would name it, and otherwise by
%% the text.
-spec replayed_column(binary(), binary(), db_state()) -> name().
replayed_column(Table, Col, #{columns := ColState}) ->
    case find_column(Col, maps:get(Table, ColState, [])) of
        {ok, Name} ->
            Name;
        error ->
            try
                binary_to_existing_atom(Col)
            catch
                error:badarg -> Col
            end
    end.

constraint_name(Table, Col, <<>>) -> fk_constraint_name(Table, Col);
constraint_name(_Table, _Col, Name) -> Name.

%% Only DDL can change what a table looks like; a backfill that names the
%% table does not, and neither does a trigger, a function, a policy, a grant
%% or a comment on it.
note_unreplayed(SQL, Stmt, #{columns := Cols} = State) ->
    case
        is_ddl(Stmt) andalso not is_neutral(Stmt) andalso
            lists:any(fun(Table) -> names_table(Stmt, Table) end, maps:keys(Cols))
    of
        true -> State#{unreplayed => maps:get(unreplayed, State, []) ++ [SQL]};
        false -> State
    end.

%% One statement only, read without its comments: a second one after a
%% function body could change anything. CASCADE can drop a default or a
%% constraint that depends on what is dropped; in a body or a string it is
%% only text.
is_neutral(Stmt) ->
    case {rebar3_kura_sql:statements(Stmt), rebar3_kura_sql:code(Stmt)} of
        {{ok, [One]}, {ok, [Code]}} ->
            (re:run(One, ?NEUTRAL_RE, [{capture, none}]) =:= match orelse
                re:run(One, ?NEUTRAL_ALTER_TABLE_RE, [{capture, none}]) =:= match) andalso
                re:run(Code, ~"\\bCASCADE\\b", [caseless, {capture, none}]) =:= nomatch;
        _ ->
            false
    end.

is_ddl(Stmt) ->
    re:run(unquoted(Stmt), ~"\\b(?:ALTER|CREATE|DROP)\\b", [caseless, {capture, none}]) =:= match.

names_table(Stmt, Table) ->
    re:run(Stmt, word(Table), [caseless, {capture, none}]) =:= match.

%% Escaped byte by byte rather than with \Q...\E, which a name holding
%% `\E` would end early.
word(Name) ->
    <<"(?<![A-Za-z0-9_$])", <<<<(escape(B))/binary>> || <<B>> <= Name>>/binary,
        "(?![A-Za-z0-9_$])">>.

escape(B) when B >= $a, B =< $z; B >= $A, B =< $Z; B >= $0, B =< $9; B >= 128 -> <<B>>;
escape(B) -> <<$\\, B>>.

%% An ON DELETE/ON UPDATE kura can express is recorded wherever it sits in the
%% tail. Anything else (DEFERRABLE, SET DEFAULT, MATCH FULL, ...) also marks the
%% constraint as hand-written: the diff leaves it alone while the schema agrees
%% with it, and refuses to regenerate it otherwise.
parse_fk_actions(Tail) ->
    fk_actions(words(Tail), #{}, owned).

fk_actions([], Acc, Ownership) ->
    {Ownership, Acc};
fk_actions([~"ON", Event | Rest], Acc, Ownership) when
    Event =:= ~"DELETE"; Event =:= ~"UPDATE"
->
    Key = fk_event(Event),
    case {maps:is_key(Key, Acc), referential_action(Rest)} of
        {false, {ok, Action, Rest1}} -> fk_actions(Rest1, Acc#{Key => Action}, Ownership);
        _ -> fk_actions(Rest, Acc, unowned)
    end;
fk_actions([_Other | Rest], Acc, _Ownership) ->
    fk_actions(Rest, Acc, unowned).

fk_event(~"DELETE") -> on_delete;
fk_event(~"UPDATE") -> on_update.

referential_action([~"CASCADE" | Rest]) -> {ok, cascade, Rest};
referential_action([~"RESTRICT" | Rest]) -> {ok, restrict, Rest};
referential_action([~"SET", ~"NULL" | Rest]) -> {ok, set_null, Rest};
referential_action([~"NO", ~"ACTION" | Rest]) -> {ok, no_action, Rest};
referential_action(_) -> error.

add_fk(Table, Col, Refs, Name, {Ownership, Parsed}, State) ->
    OnDelete = maps:get(on_delete, Parsed, undefined),
    OnUpdate = maps:get(on_update, Parsed, undefined),
    Unowned = Ownership =:= unowned,
    State1 = update_col(Table, Col, {fk, Refs, OnDelete, OnUpdate}, State),
    State2 = put_fk_meta(fk_names, {Table, Col}, name_if_custom(Table, Col, Name), State1),
    put_fk_meta(fk_unowned, {Table, Col}, Unowned, State2).

name_if_custom(Table, Col, Name) ->
    case fk_constraint_name(Table, Col) of
        Name -> undefined;
        _ -> Name
    end.

put_fk_meta(Key, ColKey, Value, State) when Value =:= undefined; Value =:= false ->
    State#{Key => maps:remove(ColKey, maps:get(Key, State, #{}))};
put_fk_meta(Key, ColKey, Value, State) ->
    State#{Key => (maps:get(Key, State, #{}))#{ColKey => Value}}.

fk_name(FkNames, Table, Col) ->
    maps:get({Table, Col}, FkNames, fk_constraint_name(Table, Col)).

drop_fk(Table, Constraint, #{columns := ColState} = State) ->
    FkNames = maps:get(fk_names, State, #{}),
    Cols = maps:get(Table, ColState, []),
    case
        [
            C#kura_column.name
         || C <- Cols,
            C#kura_column.references =/= undefined,
            fk_name(FkNames, Table, C#kura_column.name) =:= Constraint
        ]
    of
        [Col | _] ->
            State1 = update_col(Table, Col, {fk, undefined, undefined, undefined}, State),
            State2 = put_fk_meta(fk_names, {Table, Col}, undefined, State1),
            {ok, put_fk_meta(fk_unowned, {Table, Col}, false, State2)};
        [] ->
            nomatch
    end.

parse_action(Action) ->
    case re:run(Action, ~"(?is)^SET\\s+DEFAULT\\s+(.+)$", [{capture, all_but_first, binary}]) of
        {match, [Value]} ->
            case parse_default_value(Value) of
                {ok, Default} -> {ok, {default, Default}};
                error -> nomatch
            end;
        nomatch ->
            parse_fixed_action(words(Action))
    end.

parse_fixed_action([~"SET", ~"NOT", ~"NULL"]) -> {ok, {nullable, false}};
parse_fixed_action([~"DROP", ~"NOT", ~"NULL"]) -> {ok, {nullable, true}};
parse_fixed_action([~"DROP", ~"DEFAULT"]) -> {ok, {default, undefined}};
parse_fixed_action(_) -> nomatch.

%% Only a literal is read. An expression's value is the database's to decide,
%% so recording its text would compare a string with whatever the schema says.
parse_default_value(Bin) ->
    case ascii_upper(Bin) of
        ~"TRUE" -> {ok, true};
        ~"FALSE" -> {ok, false};
        ~"NULL" -> {ok, undefined};
        _ -> parse_literal(Bin)
    end.

parse_literal(Bin) ->
    case re:run(Bin, ~"(?s)^'((?:[^']|'')*)'$", [{capture, all_but_first, binary}]) of
        {match, [Inner]} -> {ok, binary:replace(Inner, ~"''", ~"'", [global])};
        nomatch -> parse_jsonb(Bin)
    end.

%% The form format_default/1 writes a map or list in. A scalar cast to jsonb
%% is an expression, left to the database like any other.
parse_jsonb(Bin) ->
    case re:run(Bin, ~"(?is)^'((?:[^']|'')*)'::jsonb$", [{capture, all_but_first, binary}]) of
        {match, [Inner]} ->
            try json:decode(binary:replace(Inner, ~"''", ~"'", [global])) of
                Value when is_map(Value); is_list(Value) -> {ok, Value};
                _ -> error
            catch
                error:_ -> error
            end;
        nomatch ->
            parse_number(Bin)
    end.

%% The forms format_default/1 writes. An exponent is left to the database,
%% which reads 1e5 as numeric where kura would have to guess integer or float.
parse_number(Bin) ->
    case re:run(Bin, ~"^-?[0-9]+(\\.[0-9]+)?$", [{capture, all_but_first, list}]) of
        {match, []} -> {ok, binary_to_integer(Bin)};
        {match, [_]} -> {ok, binary_to_float(Bin)};
        nomatch -> error
    end.

%% SQL keywords are ASCII. string:uppercase/1 would also raise on a statement
%% that is not valid UTF-8, such as Latin-1 seed data.
words(Bin) ->
    binary:split(ascii_upper(Bin), [~" ", ~"\t", ~"\r", ~"\n"], [global, trim_all]).

ascii_upper(Bin) ->
    <<<<(upper(B))>> || <<B>> <= Bin>>.

upper(B) when B >= $a, B =< $z -> B - 32;
upper(B) -> B.

update_col(Table, ColName, Change, #{columns := ColState} = State) ->
    case ColState of
        #{Table := Cols} ->
            NewCols = [change_col(C, ColName, Change) || C <- Cols],
            State#{columns => ColState#{Table => NewCols}};
        #{} ->
            State
    end.

change_col(#kura_column{name = Name} = C, Name, {nullable, Val}) ->
    C#kura_column{nullable = Val};
change_col(#kura_column{name = Name} = C, Name, {default, Val}) ->
    C#kura_column{default = Val};
change_col(#kura_column{name = Name} = C, Name, {fk, Refs, OnDelete, OnUpdate}) ->
    C#kura_column{references = Refs, on_delete = OnDelete, on_update = OnUpdate};
change_col(C, _Name, _Change) ->
    C.
