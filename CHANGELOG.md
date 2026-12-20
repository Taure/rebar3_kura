# Changelog

## [Unreleased]

### Upgrade notes

- A schema with an embed declared only in `embeds/0`, and no field of the same name in `fields/0`, now gets an `add_column ... jsonb` for that embed on the next compile. `rebar3 kura check` fails until that migration is committed, so run `rebar3 kura compile` once after upgrading and commit the migration it writes

### Deprecated

- `rebar3 kura gen_auth` prints a deprecation warning. gen_auth now belongs to rebar3_nova: use `rebar3 nova gen_auth`, which targets nova_auth 0.3. `rebar3 kura gen_auth` still generates the same files as before and will be removed in a future release

### Added

- `rebar3 kura gen_migration --name <name> [--up file.sql] [--down file.sql] [--app <app>]` creates a migration for what the schema diff cannot express, such as a trigger and its function. Without SQL files `up/0` and `down/0` are empty; with them each statement in the file becomes one `{execute, SQL}`, split at `;` outside strings, quoted identifiers, dollar-quoted bodies and comments. `--up` needs `--down`. The files must be PostgreSQL in UTF-8: a body that is not dollar-quoted (`BEGIN ATOMIC`, a SQLite-style trigger, a rule with several commands) and a control or bidirectional formatting character are refused with their line. The file is versioned after every existing migration, formatted with the project's erlfmt, and never overwrites one (#69)
- Replay skips, without a warning, a single statement that cannot change a column, a default, a key or an index: `CREATE TRIGGER`, `CREATE FUNCTION`, `CREATE PROCEDURE`, `DROP TRIGGER`/`FUNCTION`/`PROCEDURE`/`POLICY`, `CREATE`/`ALTER POLICY`, `GRANT`, `REVOKE`, `COMMENT ON`, and `ALTER TABLE` that only enables or disables a trigger or row-level security. One holding `CASCADE` outside a string, a body or a comment is still reported
- `gen_schemas` reads a pgvector column's dimension, so `vector(N)` becomes `{vector, N}` instead of a bare `vector`, and `vector(N)[]` becomes `{array, {vector, N}}`
- The first generated migration that adds a vector column starts `up/0` with a commented-out `{execute, ~"CREATE EXTENSION IF NOT EXISTS vector"}`, for PostgreSQL, unless the history has ever had a vector column or creates the extension. Replay reads `CREATE EXTENSION [IF NOT EXISTS] name` for this. `kura_schema_diff:required_extensions/2` lists what a set of ops needs

### Changed

- A generated migration is versioned one second after the latest migration in `src/migrations/` when that one is at or past the current time, instead of before it, so it always runs and replays last. Versions compare as the integer their 14 digits spell, as kura's migrator orders them, so one that is not a valid date counts too
- `rebar3 kura check` is documented to run before anything that compiles: the compile hook writes the missing migration first, so a check after `rebar3 compile`, `eunit` or `ct` always passes. If your CI runs `kura check` after a compiling step, move it before, or fail the build when the step left changes (`git diff --exit-code` and no untracked files under `src/migrations`)
- `rebar3 kura setup` suggests `{kura, "~> 2.31"}` and `{kura_postgres, "~> 1.2"}`, and the generated repo module has no `start/0`: kura starts the pool from the `{repos, #{...}}` config at boot
- Generated migrations, and the repo module `setup` writes, are written through erlfmt when the project lists it in `project_plugins` or `plugins`, with its `print_width` and pragma setting, so `rebar3 fmt --check` passes right after generation. An erlfmt that is only a dependency is not used
- An index declared in `indexes/0` with a `name` is created, dropped and rolled back under that name, so a rollback no longer fails with "index does not exist" and removing one of two indexes on a column drops that one. A changed `name`, or a change to `using`, `opclass` or `with` alone, generates a drop and a create of the index. An undeclared name matches the index under the generated name first, then any alike index whose name no declaration claims, so a column rename or a migration-chosen name is not drift. Default naming is unchanged. Earlier versions created a named index under the generated name, so the first diff drops such an index and recreates it under its declared name
- A `name` in `indexes/0` that is not a binary of 1 to 63 bytes aborts with `invalid_index_name`, as kura with Taure/kura#212 does, instead of being ignored. Two entries that resolve to the same index name, in any tables, abort with `duplicate_index_name`
- A named index with only `unique`, `where` and `concurrently` is generated as the 5-tuple `create_index`, which kura honours before Taure/kura#212, though only from kura 2.25.0 for `concurrently`. A named index with `using`, `opclass` or `with` is generated in the map form, which needs the app on kura 2.27.0 or later: older kura ignores the `name` and those options there and builds a plain btree under the generated name
- Requires kura 2.31.1 or a later 2.x. The plugin's kura is the one that reads the project's schemas while it compiles. kura 2.24 added `kura_schema:forget(Mod)`, so an edited `key/0` is read fresh in a running VM, and 2.27 honours a map-form index `name` and takes `using`, `opclass` and `with`
- New tables that reference each other in a cycle abort with `reference_cycle` instead of generating `create_table` ops no order can run (#41)
- A change to an existing table's set of primary key columns (a field gaining or losing `primary_key = true`, a new key field, a dropped key field) aborts with `primary_key_changed`, naming the table, the column and the expected key constraint, instead of generating nothing or an `add_column` that cannot run. Replay reads the hand-written `DROP CONSTRAINT` / `ADD PRIMARY KEY` that makes the change, and a table rebuild from `create_table/4` and `drop_table` for SQLite (#53)

### Fixed

- A map or list default is written as a `jsonb` literal, `'{"wildcard":true}'::jsonb`, as kura writes it in a `create_table`, in the `SET DEFAULT` a changed default generates; it was written as an Erlang term, which PostgreSQL rejects. Replay reads the literal back, and a map with atom keys is the same default as the JSON it encodes to, so the next run reports no drift (#68). One that is not JSON aborts with `default_not_json`, naming the table and column
- An atom default other than `true` and `false` is written as a quoted literal, `'active'`, as kura writes it; it was written bare, which PostgreSQL reads as a column name. The literal replayed back is the same default as the atom
- A field's `column` is no longer turned into an atom at generation time. `kura_schema_diff` carries it as the binary: `field_to_column/1`, the desired state and the operations name such a column `~"email_address"` where they named it `email_address`, and compare names by their text, so a history that names the column by the atom is not drift. The generated migration writes the name as a quoted atom, `name = 'email_address'`, and so compiles for any column text. `t:kura_schema_diff:name/0` is the type. Replay also reads a statement about a column, or a foreign key to one, that no atom names
- An embed declared only in `embeds/0` gets its `jsonb` column; it used to get none unless `fields/0` declared it too. A schema with such an embed gets an `add_column ... jsonb` migration on the next compile, and `rebar3 kura check` fails until that migration is committed. A field named like an embed keeps its type and nullability but not its `column`, matching what kura reads and writes
- A schema module that another schema embeds gets no table when it has no `table/0` or the `table() -> ~"_embedded"` placeholder older kura guides showed, even when it declares `-behaviour(kura_schema)`; `compile` and `check` warn by name. An embedded module naming any other table keeps it, with a warning
- `embeds/0` raising aborts with `embeds_failed`, naming the schema, as `associations/0` does
- Generated `up/0` creates a new table after the new tables it references, and `down/0` undoes every step of `up/0` in exactly the reverse order, across tables and columns, so a rollback no longer drops a table a new column or foreign key still references (#41)
- Replay reads `{create_table, Name, Columns, Constraints}`: the table was missing from the replayed state, so the next run generated a second `create_table` for it. A `primary_key` constraint marks its columns; a table's `unique` constraints are reported together, once, like an unreplayed `execute`, and `check` constraints, which no diff depends on, are not reported (#52)
- `concurrently` is not compared, so turning it on or off no longer drops and rebuilds an index. A new index keeps it
- Replay of a 5-tuple `create_index` keeps `concurrently`
- Replay of a `rename_column` rewrites every table's `references` to the renamed column, as Postgres does, so the next run no longer drops and re-adds those foreign keys (#54)
- The primary key is read through `kura_schema:key/1`, so a schema that declares it with `key/0` and no `primary_key = true` flags, kura's documented composite form, gets a keyed table and no false `primary_key_changed` refusal
- A new table whose schema declares a composite primary key is generated as `{create_table, Name, Columns, [{primary_key, Key}]}` rather than a `create_table/3` that declares `PRIMARY KEY` on every key column and fails. Its key columns are written `nullable = false`, because SQLite, unlike PostgreSQL, lets a composite key column hold NULL. A key column left nullable in an existing hand-written migration is not reported as drift: PostgreSQL already holds it NOT NULL and SQLite cannot `SET NOT NULL`, so on SQLite such a table needs the rebuild described in the README

## [0.6.0] - 2026-02-27

### Changed

- Bump kura dependency to `~> 1.2`

## [0.5.0] - 2026-02-14

### Added

- Makefile for test and quality checks (`make test`, `make check`)

### Changed

- Bump kura dependency to `~> 0.5` (embedded schemas, many-to-many, schemaless changesets)

## [0.4.2] - 2026-02-14

### Changed

- Updated README with setup command docs and current version
- Added ex_doc configuration for hex documentation

## [0.4.1] - 2026-02-14

### Changed

- Bump kura dependency to `~> 0.4`
- Remove dialyzer nowarn on `types_equal/2` (enum type now in kura PLT)

## [0.4.0] - 2026-02-14

### Added

- `types_equal/2` in `kura_schema_diff` to handle enum type equality
- Prevents no-op `ALTER TABLE` when only enum values change (both map to `VARCHAR(255)`)

## [0.3.0] - 2026-02-14

### Added

- `rebar3 kura setup` command for bootstrapping Kura in a project
- Generates repo module with all kura_repo_worker wrappers
- Creates `src/migrations/` directory
- Checks kura dependency and provider hook configuration
- `--name` flag to customize repo module name (default: `APPNAME_repo`)

### Changed

- Kura dependency switched from git to hex (`~> 0.3`)

## [0.2.0] - 2026-02-14

### Added

- Xref, dialyzer, and erlfmt checks
- PropEr property-based tests
- Migration rendering tests

## [0.1.0] - 2026-02-14

### Added

- Pre-compile provider that diffs kura_schema modules against existing migrations
- Auto-generates migration `.erl` files for new tables, added/dropped columns, and type changes
- Idempotent — no migration generated when schemas match migrations
- Timestamp collision avoidance
- Does not auto-generate destructive `drop_table` operations
