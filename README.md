# rebar3_kura

Rebar3 plugin for [Kura](https://github.com/Taure/kura) — auto-generates migration files from schema changes and bootstraps new projects.

## Installation

Add the plugin to your `rebar.config`:

```erlang
{project_plugins, [
    {rebar3_kura, "~> 0.16"}
]}.

{provider_hooks, [
    {pre, [{compile, {kura, compile}}]}
]}.
```

## Commands

### `rebar3 kura compile`

Runs automatically as a pre-compile hook. Diffs your `kura_schema` modules against existing migrations and generates new migration files when changes are detected.

```
$ rebar3 compile
===> kura: generated src/migrations/m20260214120000_create_pets.erl
```

When the project lists [erlfmt](https://github.com/WhatsApp/erlfmt) in `project_plugins` (or `plugins`), the generated migration is written through it, with the `print_width` and pragma setting (`require_pragma`, `insert_pragma`, `delete_pragma`) from the project's `{erlfmt, [...]}` config, so `rebar3 fmt --check` passes right after a migration is generated. The repo module `rebar3 kura setup` writes is formatted the same way. An erlfmt that is only a dependency is not the project's formatter and is not used. Without the plugin the file is written as rendered.

The plugin depends on kura itself to read your schemas. Keep your project on a kura release the plugin's pin (2.31.1 or a later 2.x) accepts: rebar3 loads only one copy of kura, and an older one can read schemas differently from the kura your app runs.

### `rebar3 kura setup`

Bootstraps Kura in a new project:

```
$ rebar3 kura setup
$ rebar3 kura setup --name my_db  # custom repo module name
```

This will:
1. Check that kura is in your deps
2. Generate a repo module (`APPNAME_repo.erl`) with all `kura_repo_worker` wrappers
3. Create the `src/migrations/` directory
4. Check that the provider hook is configured
5. Print remaining manual setup steps

### `rebar3 kura check`

CI gate. Fails the build if your `kura_schema` modules have drifted from the migration history, without generating any files. Pair it with `compile` (which does the fix).

```
$ rebar3 kura check     # exit 1 with a drift report, or 0 if clean
```

Run it **before** anything that compiles the project. The pre-compile hook writes the missing migration during `rebar3 compile`, and so during `eunit`, `ct`, `dialyzer` and every other command that compiles first, so a `check` that runs after one of them always reports no drift. `check` compiles the schemas and migrations it reads on its own, so it works on a fresh checkout. To also catch a migration that a later step generates, fail the build when the working tree changed:

```yaml
- run: rebar3 kura check
- run: rebar3 compile
- run: test -z "$(git status --porcelain)"
```

### `rebar3 kura gen_schemas`

Bootstraps `kura_schema` modules from an existing PostgreSQL database (the `db pull` / `inspectdb` move). Introspects the catalog through your app's configured backend and emits schemas only, never migrations.

```
$ rebar3 kura gen_schemas
$ rebar3 kura gen_schemas --force    # overwrite existing schema files
$ rebar3 kura gen_schemas --strict   # abort on any skipped column or table
```

A table or column whose name is not a lowercase ASCII identifier (`[a-z_][a-z0-9_]*`, 63 bytes at most) is skipped with a warning, as is a column of an unsupported type (`--strict` aborts on either). A name that passes and is not a plain atom is written quoted, so a column called `end` or `_id` generates a module that compiles. A pgvector `vector(N)` column is generated as `{vector, N}` (`{array, {vector, N}}` for `vector(N)[]`), and one without a dimension as `vector`.

**Baseline the existing schema.** After `gen_schemas`, a `rebar3 compile` generates `create_table` migrations for tables that already exist — applying them would fail. Baseline them once with `kura_migrator:fake(Repo)`, which records every pending migration as applied **without running its DDL**, then migrate for real from there:

```erlang
%% one-off, e.g. from `rebar3 shell` or a boot step
kura_migrator:fake(my_app_repo).
%% subsequent real migrations run normally
kura_migrator:migrate(my_app_repo).
```

`fake` stamps *all* pending migrations, so only run it when every pending migration matches already-existing schema (check migration status first). Requires kura >= 2.18.

### `rebar3 kura lint_migrations`

CI gate that flags unsafe migration DDL (drop table/column, rename, in-place retype, `NOT NULL` without a default) before it reaches a running database. Runs kura's own unsafe-operation check over each migration's `up/0`.

```
$ rebar3 kura lint_migrations          # exit 1 on a finding, or 0 if clean
$ rebar3 kura lint_migrations --warn   # report only, always exit 0
```

Honours each migration's optional `safe/0` callback as a per-operation opt-out.

### `rebar3 kura gen_migration`

Creates a migration for what the schema diff cannot express: a trigger and its function, a `CHECK` constraint over several columns, a row-level security policy, a grant, a `drop_table`, a primary key change. These are what the rest of this README calls hand-written migrations: the plugin creates the file, you supply the operations.

```
$ rebar3 kura gen_migration --name events_sequence_guard
===> kura: generated src/migrations/m20261220120000_events_sequence_guard.erl

$ rebar3 kura gen_migration --name events_sequence_guard \
    --up sql/events_sequence_guard_up.sql --down sql/events_sequence_guard_down.sql
```

| Option | |
|---|---|
| `--name`, `-n` | Required. Lower-case snake_case: a letter, then letters, digits and `_`, at most 200 characters |
| `--up`, `-u` | PostgreSQL file whose statements become `up/0` |
| `--down`, `-d` | PostgreSQL file whose statements become `down/0`; required with `--up` |
| `--app`, `-a` | The application to write into, when the project has several |

The version is the current UTC time, as `compile` takes it, or one second after the latest migration in `src/migrations/` when that one is at or past it, so the new migration always runs last. An existing file is never overwritten. The file goes through the project's erlfmt like a generated migration, and has no `-include_lib` for ELP to call unused.

Without `--up` and `--down`, `up/0` and `down/0` return `[]` for you to fill in. With them, each file is split into statements at every `;` outside a string, a quoted identifier, a dollar-quoted body and a comment, and each statement becomes one `{execute, SQL}`, in file order: kura sends an `execute` as one statement, so a function and its trigger have to be two. A statement over several lines is written as a triple-quoted sigil, so it reads in the migration as it did in the file. Comments outside quoted text are dropped; a comment inside a function body is kept. The SQL files are read once, and the migration holds the SQL from then on, so review the migration. `--up` without `--down` is refused: give the SQL that undoes it, so the migration can be rolled back.

The files must be PostgreSQL, in UTF-8. A leading byte order mark is dropped, and CRLF line breaks become LF, inside string literals and dollar-quoted bodies too. A control character other than tab and line break, or a bidirectional formatting character such as U+202E, is refused with its line, since it can make the SQL read differently from what it does. A body the splitter would cut at its first `;` is refused with the line its statement starts on, rather than split into fragments: `BEGIN ATOMIC ... END`, a SQLite-style `CREATE TRIGGER ... BEGIN ... END`, a `;` inside parentheses such as `CREATE RULE ... DO (...; ...)`, and a lone `END`. Write a function body in dollar quotes, `AS $$ ... $$`, and put a trigger's body in a function.

With `events_sequence_guard_up.sql`:

```sql
-- Refuse a row that does not extend the tenant's chain.
CREATE FUNCTION events_sequence_guard() RETURNS trigger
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
```

and `events_sequence_guard_down.sql`:

```sql
DROP TRIGGER events_sequence_guard ON events;
DROP FUNCTION events_sequence_guard();
```

the generated migration is:

```erlang
-module(m20261220120000_events_sequence_guard).
-moduledoc false.
-behaviour(kura_migration).
-export([up/0, down/0]).

-spec up() -> [kura_migration:operation()].
up() ->
    [
        {execute,
            ~"""
        CREATE FUNCTION events_sequence_guard() RETURNS trigger
        LANGUAGE plpgsql AS $$
        BEGIN
          IF NEW.sequence_num <> (SELECT coalesce(max(sequence_num), 0) + 1
                                  FROM events WHERE tenant_id = NEW.tenant_id) THEN
            RAISE EXCEPTION 'sequence_num % is not the head + 1', NEW.sequence_num;
          END IF;
          RETURN NEW;
        END
        $$
        """},
        {execute,
            ~"""
        CREATE TRIGGER events_sequence_guard BEFORE INSERT ON events
          FOR EACH ROW EXECUTE FUNCTION events_sequence_guard()
        """}
    ].

-spec down() -> [kura_migration:operation()].
down() ->
    [
        {execute, ~"DROP TRIGGER events_sequence_guard ON events"},
        {execute, ~"DROP FUNCTION events_sequence_guard()"}
    ].
```

The next `compile` replays it with the rest of the history (see [Hand-written `execute` in migration history](#hand-written-execute-in-migration-history)) and says the schemas are up to date. A statement that cannot change a table, like the two above, is skipped without a warning.

### `rebar3 kura gen_auth` (deprecated)

Deprecated: gen_auth now belongs to [rebar3_nova](https://github.com/novaframework/rebar3_nova). Use `rebar3 nova gen_auth`, which targets [nova_auth](https://github.com/novaframework/nova_auth) 0.3. `rebar3 kura gen_auth` prints a deprecation warning and still generates the same authentication schema and migration scaffolding as before; it will be removed in a future release.

## Auto-migration

The pre-compile hook detects:

- **New tables** — schema exists, no migration history
- **Added columns** — field in schema, not in migration history
- **Dropped columns** — column in migration history, not in schema
- **Type changes** — same column name, different type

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

## How it works

1. Change a schema (e.g., add a field to `pet.erl`)
2. Run `rebar3 compile`
3. The pre-compile hook diffs schemas against existing migrations
4. If changes are detected, a new migration `.erl` file is generated in `src/migrations/`
5. The main compile step compiles everything including the new migration
6. Next `rebar3 compile` — no diff, no new migration (idempotent)

## License

MIT
