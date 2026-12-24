# Commands

## `rebar3 kura compile`

Runs automatically as a pre-compile hook. Diffs your `kura_schema` modules against existing migrations and generates new migration files when changes are detected.

```
$ rebar3 compile
===> kura: generated src/migrations/m20260214120000_create_pets.erl
```

When the project lists [erlfmt](https://github.com/WhatsApp/erlfmt) in `project_plugins` (or `plugins`), the generated migration is written through it, with the `print_width` and pragma setting (`require_pragma`, `insert_pragma`, `delete_pragma`) from the project's `{erlfmt, [...]}` config, so `rebar3 fmt --check` passes right after a migration is generated. The repo module `rebar3 kura setup` writes is formatted the same way. An erlfmt that is only a dependency is not the project's formatter and is not used. Without the plugin the file is written as rendered.

The plugin depends on kura itself to read your schemas. Keep your project on a kura release the plugin's pin (2.31.1 or a later 2.x) accepts: rebar3 loads only one copy of kura, and an older one can read schemas differently from the kura your app runs.

## `rebar3 kura setup`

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

## `rebar3 kura check`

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

## `rebar3 kura gen_schemas`

Bootstraps `kura_schema` modules from an existing PostgreSQL database (the `db pull` / `inspectdb` move). Introspects the catalog through your app's configured backend and emits schemas only, never migrations.

```
$ rebar3 kura gen_schemas
$ rebar3 kura gen_schemas --force    # overwrite existing schema files
$ rebar3 kura gen_schemas --strict   # abort on any skipped column or table
```

A table or column whose name is not a lowercase ASCII identifier (`[a-z_][a-z0-9_]*`, 63 bytes at most) is skipped with a warning, as is a column of an unsupported type (`--strict` aborts on either). A name that passes and is not a plain atom is written quoted, so a column called `end` or `_id` generates a module that compiles. A pgvector `vector(N)` column is generated as `{vector, N}` (`{array, {vector, N}}` for `vector(N)[]`), and one without a dimension as `vector`.

**Baseline the existing schema.** After `gen_schemas`, a `rebar3 compile` generates `create_table` migrations for tables that already exist, and applying them would fail. Baseline them once with `kura_migrator:fake(Repo)`, which records every pending migration as applied **without running its DDL**, then migrate for real from there:

```erlang
%% one-off, e.g. from `rebar3 shell` or a boot step
kura_migrator:fake(my_app_repo).
%% subsequent real migrations run normally
kura_migrator:migrate(my_app_repo).
```

`fake` stamps *all* pending migrations, so only run it when every pending migration matches already-existing schema (check migration status first). Requires kura >= 2.18.

## `rebar3 kura lint_migrations`

CI gate that flags unsafe migration DDL (drop table/column, rename, in-place retype, `NOT NULL` without a default) before it reaches a running database. Runs kura's own unsafe-operation check over each migration's `up/0`.

```
$ rebar3 kura lint_migrations          # exit 1 on a finding, or 0 if clean
$ rebar3 kura lint_migrations --warn   # report only, always exit 0
```

Honours each migration's optional `safe/0` callback as a per-operation opt-out.

## `rebar3 kura gen_migration`

Creates a migration for what the schema diff cannot express: a trigger and its function, a `CHECK` constraint over several columns, a row-level security policy, a grant, a `drop_table`, a primary key change. These are what the [auto-migration guide](auto-migration.md) calls hand-written migrations: the plugin creates the file, you supply the operations.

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

The next `compile` replays it with the rest of the history (see [Hand-written `execute` in migration history](auto-migration.md#hand-written-execute-in-migration-history)) and says the schemas are up to date. A statement that cannot change a table, like the two above, is skipped without a warning.

## `rebar3 kura gen_auth` (deprecated)

Deprecated: gen_auth now belongs to [rebar3_nova](https://github.com/novaframework/rebar3_nova). Use `rebar3 nova gen_auth`, which targets [nova_auth](https://github.com/novaframework/nova_auth) 0.3. `rebar3 kura gen_auth` prints a deprecation warning and still generates the same authentication schema and migration scaffolding as before; it will be removed in a future release.
