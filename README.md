# rebar3_kura

[![Hex](https://img.shields.io/hexpm/v/rebar3_kura.svg)](https://hex.pm/packages/rebar3_kura)
[![Docs](https://img.shields.io/badge/hex-docs-purple.svg)](https://hexdocs.pm/rebar3_kura)
[![CI](https://github.com/Taure/rebar3_kura/actions/workflows/ci.yml/badge.svg)](https://github.com/Taure/rebar3_kura/actions/workflows/ci.yml)
[![License](https://img.shields.io/hexpm/l/rebar3_kura.svg)](LICENSE)

rebar3_kura is a rebar3 plugin for [Kura](https://github.com/Taure/kura) that writes your migrations from your schemas.

## What is it?

Change a `kura_schema` module, run `rebar3 compile`, and the plugin diffs
the schemas against the migration history and generates the migration:
new tables, added and dropped columns, type changes, indexes and foreign
keys. It also gates CI on schema drift and unsafe DDL, and bootstraps
schemas from an existing PostgreSQL database.

## Install

```erlang
{project_plugins, [{rebar3_kura, "~> 0.19"}]}.

{provider_hooks, [
    {pre, [{compile, {kura, compile}}]}
]}.
```

```
$ rebar3 compile
===> kura: generated src/migrations/m20260214120000_create_pets.erl
```

The plugin reads your schemas with its own copy of kura, so keep the
project on a kura release its pin accepts (2.31.1 or a later 2.x).
Migrations run from your application with `kura_migrator:migrate/1`.

## Commands

| Command | What it does |
| --- | --- |
| `rebar3 kura compile` | generates a migration for schema changes; runs as the pre-compile hook |
| `rebar3 kura check` | fails when schemas have drifted from the migration history (CI gate) |
| `rebar3 kura lint_migrations` | fails on unsafe DDL: drops, renames, retypes, `NOT NULL` without a default |
| `rebar3 kura gen_migration --name N` | creates a migration for what the diff cannot express (triggers, grants, `drop_table`) |
| `rebar3 kura gen_schemas` | generates schemas from an existing PostgreSQL database |
| `rebar3 kura setup` | adds a repo module and `src/migrations/` to a new project |

A `drop_table` and a primary key change are never generated: write them
in a migration from `gen_migration`.

## Documentation

- [Commands](guides/commands.md): every option, and running `check` in CI
- [Auto-migration](guides/auto-migration.md): what the diff detects,
  column names, indexes, primary and foreign keys, pgvector, enums
- [Changelog](CHANGELOG.md)
- [Kura's guides](https://hexdocs.pm/kura)

## License

MIT. See [LICENSE](LICENSE).
