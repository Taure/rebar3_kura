# Auto-migration

## How it works

1. Change a schema (e.g., add a field to `pet.erl`)
2. Run `rebar3 compile`
3. The pre-compile hook diffs schemas against existing migrations
4. If changes are detected, a new migration `.erl` file is generated in `src/migrations/`
5. The main compile step compiles everything including the new migration
6. Next `rebar3 compile`: no diff, no new migration (idempotent)

## What it detects

The pre-compile hook detects:

- **New tables** - schema exists, no migration history
- **Added columns** - field in schema, not in migration history
- **Dropped columns** - column in migration history, not in schema
- **Type changes** - same column name, different type

It does **not** auto-generate:

- `drop_table` operations (destructive: write one in a migration from `rebar3 kura gen_migration`)
- Primary key changes (refused, see below)

A table's primary key is the schema's own, as `kura_schema:key/1` resolves
it: the optional `key/0` callback when the schema has one, otherwise the
fields marked `primary_key = true`. A new table with a composite key is
generated as `{create_table, Name, Columns, [{primary_key, Key}]}`, in that
key order and with the key columns `NOT NULL`, since `PRIMARY KEY` on each
column would declare the key more than once.

New tables are created after the new tables they reference, and `down/0`
drops them in the reverse order. New tables that reference each other in a
cycle abort with `reference_cycle`: no order of `CREATE TABLE` can declare
all their foreign keys inline, so they need a hand-written migration.

### Fields stored under another column name

A field with `column = ~"email_address"` generates a column of that name.
`key/0`, `foreign_key` and a `ref`'s `fields` and `target_key` name fields,
and the generated key and `REFERENCES` name their columns. `indexes/0` is
DDL and names columns, by an atom or by the binary. The generator does not
read `constraints/0`.

The generator makes no atom of such a name: `kura_schema_diff` carries it as
the binary, and two names are the same column when their text is. The
migration writes it as a quoted atom (`name = 'email_address'`), so any
text works, `~"user handle"` included.

Giving an existing field a `column`, or changing it, generates an
`add_column` and a `drop_column`: the schema does not say that the data
moved, so write a `rename_column` by hand when it did.

`timestamps/0`, `redact/0` and `tenant_scoped/0` change how kura treats
fields at run time and generate nothing: a timestamp field is a column only
because `fields/0` declares it.

### Index names and options

`indexes/0` entries are matched to the migration history by columns and
options (`unique`, `where`, `using`, `opclass`, `with`). `concurrently`
is how an index is built, not part of it, so it is not compared, but a new
index is generated with it. A `name` must be a binary of 1 to 63 bytes, or
the run aborts with `invalid_index_name`. Index names are per Postgres
schema, so two entries that resolve to the same name, declared or
generated, in any tables, abort with `duplicate_index_name`. A declared name matches only the index of
that name, so changing it, or changing an option of a named index, drops
the index and creates it again. Without a `name`, an index under the
generated name is matched first, then any alike index whose name no other
entry declares.

A named index with only `unique`, `where` and `concurrently` is generated
as `{create_index, Name, Table, Columns, Opts}`. kura honours the name
there on any version, and `concurrently` from kura 2.25.0. A named index
with `using`, `opclass` or `with` is generated in the map form, which needs
the app on kura 2.27.0 or later.
Older kura ignores the name and those options there and builds a plain
btree under the generated name.

### Primary key changes

A change to the set of primary key columns of a table that already exists is
refused, not generated: a field gaining or losing `primary_key = true`, a new
field declared as a key, or a key field removed. The run aborts with
`primary_key_changed`, naming the table, the column and the constraint the
key lives under. Dropping the old key fails while another table's foreign key
depends on it, and only the author knows which of those to move first, so the
change needs a hand-written migration. Replay reads either way of writing it,
and the refusal clears once that migration exists.

On PostgreSQL, two statements, each in its own `execute`:

- `ALTER TABLE t DROP CONSTRAINT name`, for the table's primary key under the
  name PostgreSQL gave it (`<table>_pkey`, with the table cut to fit 63
  bytes) or the name a replayed `ADD CONSTRAINT` gave it. The key's columns
  stay `NOT NULL`, as they do in PostgreSQL.
- `ALTER TABLE t ADD [CONSTRAINT name] PRIMARY KEY (c, ...)`

SQLite cannot alter a primary key, so rebuild the table from structured
operations, which replay reads on any backend:

```erlang
up() ->
    [{create_table, ~"t_rebuild", Cols, [{primary_key, [a, b]}]},
     {execute, ~"INSERT INTO t_rebuild (a, b) SELECT a, b FROM t"},
     {drop_table, ~"t"},
     {create_table, ~"t", Cols, [{primary_key, [a, b]}]},
     {execute, ~"INSERT INTO t (a, b) SELECT a, b FROM t_rebuild"},
     {drop_table, ~"t_rebuild"}].
```

### Foreign keys from associations

A `belongs_to` in `associations/0` generates the `REFERENCES` clause on the
column of the field it names. `on_delete` on the `#kura_assoc{}` is carried through, so a
cascade rule needs no hand-written migration:

```erlang
associations() ->
    [#kura_assoc{name = owner, type = belongs_to, schema = my_user,
                 foreign_key = owner_id, on_delete = cascade}].
```

Omitting `on_delete` generates `ON DELETE NO ACTION`, as before.

Editing an association on a table that **already exists** generates a
migration too, not just a new table or a new column. A changed `references`
or `on_delete` lowers to an explicit `ALTER TABLE ... DROP CONSTRAINT`
followed by `ADD CONSTRAINT`, because no dialect kura targets can change a
referential action in place. Removing the `belongs_to` generates the `DROP`
on its own. The constraint is named `<table>_<column>_fkey`, which is the
name PostgreSQL gives the one an inline `REFERENCES` creates. A dialect with
no `ALTER TABLE ... DROP CONSTRAINT` (SQLite) will reject the generated
migration when it runs, the same way it already rejects a generated
`SET NOT NULL`.

One transition is refused rather than generated: if the existing constraint
carries an `ON UPDATE` action, regenerating it from the schema would silently
drop that clause, because no schema can declare `on_update`. That aborts with
`fk_on_update_not_owned` and asks for a hand-written migration.

An association the generator cannot resolve aborts the run and names the
schema, the association and the reason. It is never silently skipped: a
dropped foreign key leaves the schema and the database disagreeing with
nothing on stdout to say so. The named failures are an undeclared target, a
target that will not load, a target that is not a schema module, a missing
`foreign_key`/`ref`, a foreign key that is not a field on the owning schema,
a parent with no primary key, and an invalid or misplaced `on_delete`.

Two of them are **scoped to the offending schema** instead of aborting: a
composite foreign key, and a parent whose own primary key is composite.
Neither is expressible as a single-column constraint and neither can be
fixed by editing the schema, so aborting would make every other table in the
application permanently ungeneratable and uncheckable. That schema's table
is skipped, `compile` and `check` warn by name on every run, and every other
table is still generated and still checked.

Targets that live in a dependency resolve too - every dependency's and
sibling app's `ebin` is added to the code path before the diff runs, which is
what lets an extension application ship schemas the host references.

### Hand-written `execute` in migration history

The diff replays the migration history to work out what the database looks
like, so a hand-written `{execute, SQL}` that changes a table kura generates
has to be understood or the next run reports drift that is not there. One
statement per `execute` is read, case-insensitively, across any whitespace,
with or without a trailing `;`, and with bare or double-quoted identifiers
(bare ones fold to lower case, as PostgreSQL folds them):

- `ALTER TABLE t ALTER [COLUMN] c SET NOT NULL` / `DROP NOT NULL`
- `ALTER TABLE t ALTER [COLUMN] c SET DEFAULT <literal>` / `DROP DEFAULT`,
  where the literal is a quoted string, a number without an exponent,
  `true`, `false`, `NULL`, or a JSON object or array as `'...'::jsonb`
- `ALTER TABLE t ADD [CONSTRAINT name] FOREIGN KEY (c) REFERENCES p (k)`,
  with optional `ON DELETE` / `ON UPDATE` of `CASCADE`, `RESTRICT`,
  `SET NULL` or `NO ACTION`
- `ALTER TABLE t DROP CONSTRAINT name`, for a foreign key replay recorded,
  under its custom name or the generated `<table>_<column>_fkey`
- `CREATE EXTENSION [IF NOT EXISTS] name`, which only turns off the
  extension hint described under pgvector columns

A custom constraint name is remembered, so a later regeneration drops and
re-adds the constraint under that name. A foreign key whose tail holds
anything else (`DEFERRABLE`, `MATCH FULL`, `ON DELETE SET DEFAULT`, ...) is
recorded as hand-written, with any `ON DELETE` it could read: the diff leaves
it alone while the schema agrees on its references and `ON DELETE`, and
aborts with `fk_not_owned` rather than regenerate it and lose the clause.

Each of these must name a table and column replay knows about, and a
`DROP CONSTRAINT` a foreign key it recorded.

A statement that cannot change a column, a default, a key or an index has
nothing to replay and is skipped: `CREATE [OR REPLACE] [CONSTRAINT] TRIGGER`,
`CREATE [OR REPLACE] FUNCTION` or `PROCEDURE`, `DROP TRIGGER`, `FUNCTION`,
`PROCEDURE` or `POLICY`, `CREATE` or `ALTER POLICY`, `GRANT`, `REVOKE`,
`COMMENT ON`, and `ALTER TABLE t` with only `ENABLE` or `DISABLE [ALWAYS |
REPLICA] TRIGGER name` or `[NO] FORCE`, `ENABLE` or `DISABLE ROW LEVEL
SECURITY`. It has to be the only statement in its `execute` and hold no
`CASCADE`, which can drop a default or a constraint along with what it drops.

Any other `execute` that names a table in the replayed state and holds
`ALTER`, `CREATE` or `DROP` outside a quoted string (`ADD CHECK`, a
multi-column constraint, a default that is an expression, a `CREATE INDEX`, a
`DO` block, several statements in one string, ...) is not replayed. `compile`
and `check` print a warning per statement, so a drift report that follows one
can be read with that in mind.

### pgvector columns

On PostgreSQL, the first migration that adds a `vector` or `{vector, N}`
column starts its `up/0` with a commented-out
`{execute, ~"CREATE EXTENSION IF NOT EXISTS vector"}`, unless a replayed table
has ever had a vector column or a replayed `execute` creates the extension.
Uncomment it unless the extension is missing and the app's role cannot create
it: pgvector is not a trusted extension, so creating it takes a superuser,
but where the cluster's bootstrap already installed it the statement is a
no-op for any role. Where roles you do not trust can create objects in a
schema on the `search_path`, add `SCHEMA <name>` to the statement so the
extension's objects land where you mean. `down/0` does not drop it. The hint is a comment because
the generator does not know the app's backend, and the statement is
PostgreSQL only.

### Table constraints in `create_table/4`

A `{create_table, Name, Columns, Constraints}` is replayed like the
three-element form. A `{primary_key, Cols}` constraint marks those columns as
the primary key. `{unique, Cols}` constraints are not modelled, so `compile`
and `check` print one warning per table that has them, the same warning as an
unreplayed `execute`: a schema declaring the same unique index sees drift
that is not there. A `{check, Expr}` constraint is not modelled either, but
nothing the diff compares depends on it, so it is not reported.

### Embedded schemas

An embed in a schema's `embeds/0` is stored in a `jsonb` column named after it, so `#kura_embed{name = metadata, ...}` generates `#kura_column{name = metadata, type = jsonb}`. A field of the same name in `fields/0` declares the column instead, with its own type and nullability. Its `column` is ignored, as kura ignores it when it reads and writes the embed: the column is always the embed's name.

An embedded schema module needs only `fields/0` and should not declare `-behaviour(kura_schema)`, since the hook reads every module that does. A module that declares it anyway and is embedded by another schema in the same app is handled by its `table/0`:

- no `table/0`, or the `~"_embedded"` placeholder older kura guides showed: no table is generated, and `compile` and `check` warn by name
- any other table name: the module is also a table schema, so its table is still generated, with a warning that it is embedded too

### Enum handling

Enum fields (`{enum, [atom()]}`) map to `VARCHAR(255)`. Changing the enum value list doesn't trigger a migration since the underlying column type is unchanged.
