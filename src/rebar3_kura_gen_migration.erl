-module(rebar3_kura_gen_migration).
-moduledoc """
`rebar3 kura gen_migration` - create a migration for SQL the schema diff
cannot express: a trigger and its function, a `CHECK` constraint over
several columns, a row-level security policy, a grant.

```sh
rebar3 kura gen_migration --name events_sequence_guard
rebar3 kura gen_migration --name events_sequence_guard \
    --up sql/events_sequence_guard_up.sql \
    --down sql/events_sequence_guard_down.sql
```

It writes `src/migrations/m<version>_<name>.erl`, formatted like a
generated migration, and never overwrites a file. The version is the
current UTC time as `YYYYMMDDHHMMSS`, as `rebar3 kura compile` takes it,
and is later than every migration already in the directory, so the new
one runs last.

Without `--up` and `--down`, `up/0` and `down/0` return `[]`, for the
operations to be written in. With them, each file is split into
statements (see `m:rebar3_kura_sql`) and each statement becomes one
`{execute, SQL}` operation, in file order. One statement per operation
is what the migrator can send, and what replay reads. The SQL files are
read once; the migration holds the SQL from then on. `--up` needs
`--down`, so the migration can be rolled back.

A file is PostgreSQL in UTF-8. A leading byte order mark is dropped and
CRLF line breaks, inside string literals too, become LF. A control
character other than tab and line break, or a bidirectional formatting
character, is refused with its line: it can hide what the SQL does.

`--name` is lower-case snake_case: a letter, then letters, digits and
`_`. In a project with several applications, `--app` names the one to
write into.

Replay reads these statements like any other `execute` in the history.
One that changes a column it understands (`SET NOT NULL`, a literal
default, a foreign key) is replayed. One that cannot change a column, a
default, a key or an index, such as `CREATE TRIGGER ... ON events` or
`CREATE FUNCTION`, is skipped without a warning. Any other DDL that names
a known table is not replayed, and `compile` and `check` print a warning
for it on every run. No statement makes the diff generate anything.
""".

-export([init/1, do/1, format_error/1]).

-ifdef(TEST).
-export([generate/3, render/3]).
-endif.

-define(PROVIDER, gen_migration).
-define(NAMESPACE, kura).
-define(DEPS, [{default, app_discovery}]).
-define(MAX_NAME, 200).

-doc "Why a file could not be read or written.".
-type file_reason() :: file:posix() | badarg | terminated | system_limit.
-type reason() ::
    missing_name
    | missing_down
    | {invalid_name, string()}
    | {unreadable, file:filename(), file_reason()}
    | {not_utf8, file:filename()}
    | {control_char, file:filename(), pos_integer()}
    | {unsupported_body, file:filename(), pos_integer()}
    | {no_statements, file:filename()}
    | {unterminated, rebar3_kura_sql:unterminated(), file:filename(), pos_integer()}
    | {exists, file:filename()}
    | {write_failed, file:filename(), file_reason()}
    | no_app
    | {choose_app, [string()]}
    | {unknown_app, string(), [string()]}.

-type opts() :: #{
    name := string() | undefined, up := string() | undefined, down := string() | undefined
}.

-doc false.
-spec init(term()) -> {ok, term()}.
init(State) ->
    Provider = providers:create([
        {name, ?PROVIDER},
        {namespace, ?NAMESPACE},
        {module, ?MODULE},
        {bare, true},
        {deps, ?DEPS},
        {example,
            "rebar3 kura gen_migration --name events_sequence_guard --up up.sql --down down.sql"},
        {opts, [
            {name, $n, "name", string, "Migration name, lower-case snake_case (required)"},
            {up, $u, "up", string, "PostgreSQL file whose statements become up/0"},
            {down, $d, "down", string,
                "PostgreSQL file whose statements become down/0 (required with --up)"},
            {app, $a, "app", string, "Application to write into (default: the only one)"}
        ]},
        {short_desc, "Create a migration for custom SQL (triggers, functions, constraints)"},
        {desc,
            "Writes src/migrations/m<version>_<name>.erl with up/0 and down/0, versioned\n"
            "after every existing migration. Empty without --up and --down; with them,\n"
            "each statement in the PostgreSQL file becomes one {execute, SQL} operation.\n"
            "Never overwrites a file."}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc false.
-spec do(term()) -> {ok, term()} | {error, {module(), term()}}.
do(State) ->
    {Args, _} = rebar_state:command_parsed_args(State),
    Opts = #{
        name => proplists:get_value(name, Args),
        up => proplists:get_value(up, Args),
        down => proplists:get_value(down, Args)
    },
    case app_dir(State, proplists:get_value(app, Args)) of
        {ok, AppDir} ->
            MigDir = filename:join([AppDir, "src", "migrations"]),
            case generate(MigDir, Opts, rebar3_kura_compile:erlfmt_opts(State)) of
                {ok, File} ->
                    rebar_api:info("kura: generated ~ts", [File]),
                    {ok, State};
                {error, Reason} ->
                    {error, {?MODULE, Reason}}
            end;
        {error, Reason} ->
            {error, {?MODULE, Reason}}
    end.

-doc false.
-spec format_error(reason()) -> iolist().
format_error(missing_name) ->
    "--name is required: rebar3 kura gen_migration --name <name>";
format_error(missing_down) ->
    "--up needs --down: give the SQL that undoes it, so the migration can be rolled back";
format_error({invalid_name, Name}) ->
    io_lib:format(
        "invalid migration name \"~ts\": use lower-case snake_case, a letter first, "
        "then letters, digits and _, at most ~b characters",
        [Name, ?MAX_NAME]
    );
format_error({unreadable, File, Reason}) ->
    io_lib:format("cannot read ~ts: ~ts", [File, file:format_error(Reason)]);
format_error({not_utf8, File}) ->
    io_lib:format("~ts is not UTF-8", [File]);
format_error({control_char, File, Line}) ->
    io_lib:format(
        "~ts:~b: control or bidirectional formatting character, which can hide what the "
        "SQL does; only tab and line break are allowed",
        [File, Line]
    );
format_error({unsupported_body, File, Line}) ->
    io_lib:format(
        "~ts:~b: this statement would be cut at a ; inside its body (BEGIN ATOMIC, a "
        "trigger body without dollar quotes, a ; inside parentheses or a lone END); "
        "the file must be PostgreSQL, with each body in dollar quotes: AS $$ ... $$",
        [File, Line]
    );
format_error({no_statements, File}) ->
    io_lib:format("~ts holds no SQL statement", [File]);
format_error({unterminated, What, File, Line}) ->
    io_lib:format("~ts:~b: ~ts is never closed", [File, Line, unterminated(What)]);
format_error({exists, File}) ->
    io_lib:format("~ts already exists, not overwriting it", [File]);
format_error({write_failed, File, Reason}) ->
    io_lib:format("cannot write ~ts: ~ts", [File, file:format_error(Reason)]);
format_error(no_app) ->
    "no application found";
format_error({choose_app, Names}) ->
    io_lib:format("several applications, choose one with --app: ~ts", [lists:join(", ", Names)]);
format_error({unknown_app, Name, Names}) ->
    io_lib:format("no application ~ts, choose one of: ~ts", [Name, lists:join(", ", Names)]).

unterminated(string) -> "the string literal opened here";
unterminated(identifier) -> "the quoted identifier opened here";
unterminated(dollar_quote) -> "the dollar-quoted body opened here";
unterminated(comment) -> "the block comment opened here".

app_dir(State, Wanted) ->
    case rebar_state:current_app(State) of
        undefined -> pick_app(rebar_state:project_apps(State), Wanted);
        App -> pick_app([App], Wanted)
    end.

pick_app([], _Wanted) ->
    {error, no_app};
pick_app([App], undefined) ->
    {ok, rebar_app_info:dir(App)};
pick_app(Apps, undefined) ->
    {error, {choose_app, app_names(Apps)}};
pick_app(Apps, Wanted) ->
    case [A || A <- Apps, binary_to_list(rebar_app_info:name(A)) =:= Wanted] of
        [App | _] -> {ok, rebar_app_info:dir(App)};
        [] -> {error, {unknown_app, Wanted, app_names(Apps)}}
    end.

app_names(Apps) ->
    [binary_to_list(rebar_app_info:name(A)) || A <- Apps].

-spec generate(file:filename(), opts(), none | [rebar3_kura_compile:fmt_opt()]) ->
    {ok, file:filename()} | {error, reason()}.
generate(_MigDir, #{name := undefined}, _FmtOpts) ->
    {error, missing_name};
generate(MigDir, #{name := Name, up := UpFile, down := DownFile}, FmtOpts) ->
    maybe
        ok ?= valid_name(Name),
        ok ?= has_down(UpFile, DownFile),
        {ok, Up} ?= read_statements(UpFile),
        {ok, Down} ?= read_statements(DownFile),
        ok ?= ensure_dir(MigDir),
        ModName = "m" ++ rebar3_kura_compile:next_version(MigDir) ++ "_" ++ Name,
        File = filename:join(MigDir, ModName ++ ".erl"),
        Source = rebar3_kura_compile:format_source(render(ModName, Up, Down), FmtOpts),
        case file:write_file(File, Source, [exclusive]) of
            ok -> {ok, File};
            {error, eexist} -> {error, {exists, File}};
            {error, Reason} -> {error, {write_failed, File, Reason}}
        end
    else
        {error, _} = Error -> Error
    end.

-spec ensure_dir(file:filename()) -> ok | {error, reason()}.
ensure_dir(MigDir) ->
    case filelib:ensure_path(MigDir) of
        ok -> ok;
        {error, Reason} -> {error, {write_failed, MigDir, Reason}}
    end.

-spec has_down(string() | undefined, string() | undefined) -> ok | {error, reason()}.
has_down(Up, undefined) when Up =/= undefined -> {error, missing_down};
has_down(_Up, _Down) -> ok.

-spec valid_name(string()) -> ok | {error, reason()}.
valid_name(Name) ->
    case
        length(Name) =< ?MAX_NAME andalso
            re:run(Name, ~"\\A[a-z][a-z0-9_]*\\z", [unicode, {capture, none}]) =:= match
    of
        true -> ok;
        false -> {error, {invalid_name, Name}}
    end.

-spec read_statements(string() | undefined) -> {ok, [binary()]} | {error, reason()}.
read_statements(undefined) ->
    {ok, []};
read_statements(File) ->
    maybe
        {ok, Bin} ?= read(File),
        {ok, [_ | _] = Statements} ?= split(File, Bin),
        {ok, Statements}
    else
        {ok, []} -> {error, {no_statements, File}};
        {error, _} = Error -> Error
    end.

-spec read(string()) -> {ok, binary()} | {error, reason()}.
read(File) ->
    case file:read_file(File) of
        {ok, Bin} ->
            case unicode:characters_to_binary(Bin) of
                Bin -> printable(File, binary:replace(no_bom(Bin), ~"\r\n", ~"\n", [global]));
                _ -> {error, {not_utf8, File}}
            end;
        {error, Reason} ->
            {error, {unreadable, File, Reason}}
    end.

no_bom(<<16#FEFF/utf8, Rest/binary>>) -> Rest;
no_bom(Bin) -> Bin.

-spec printable(string(), binary()) -> {ok, binary()} | {error, reason()}.
printable(File, Bin) ->
    Hidden = [
        ~"[\\x{0}-\\x{8}\\x{B}-\\x{1F}\\x{7F}-\\x{9F}\\x{200B}-\\x{200F}",
        ~"\\x{202A}-\\x{202E}\\x{2066}-\\x{2069}\\x{FEFF}]"
    ],
    case re:run(Bin, Hidden, [unicode, {capture, first, index}]) of
        {match, [{Pos, _}]} ->
            Before = binary:part(Bin, 0, Pos),
            {error, {control_char, File, length(binary:matches(Before, ~"\n")) + 1}};
        nomatch ->
            {ok, Bin}
    end.

-spec split(string(), binary()) -> {ok, [binary()]} | {error, reason()}.
split(File, Bin) ->
    case rebar3_kura_sql:statements(Bin) of
        {ok, Statements} -> {ok, Statements};
        {error, {unterminated, What, Line}} -> {error, {unterminated, What, File, Line}};
        {error, {unsupported_body, Line}} -> {error, {unsupported_body, File, Line}}
    end.

-spec render(string(), [binary()], [binary()]) -> iolist().
render(ModName, Up, Down) ->
    [
        "-module(",
        ModName,
        ").\n"
        "-moduledoc false.\n"
        "-behaviour(kura_migration).\n"
        "-export([up/0, down/0]).\n"
        "\n"
        "-spec up() -> [kura_migration:operation()].\n"
        "up() ->\n"
        "    ",
        ops(Up),
        ".\n"
        "\n"
        "-spec down() -> [kura_migration:operation()].\n"
        "down() ->\n"
        "    ",
        ops(Down),
        ".\n"
    ].

ops([]) ->
    "[]";
ops(Statements) ->
    [
        "[\n",
        lists:join(",\n", [["        {execute, ", literal(S), "}"] || S <- Statements]),
        "\n    ]"
    ].

%% The delimiter is one quote longer than any run of quotes in the text,
%% which cannot then end it early.
literal(Statement) ->
    case binary:match(Statement, ~"\n") of
        nomatch ->
            Escaped = binary:replace(
                Statement, [<<$\\>>, <<$">>], <<$\\>>, [global, {insert_replaced, 1}]
            ),
            [$~, $", Escaped, $"];
        _ ->
            Quotes = lists:duplicate(max(3, longest_quote_run(Statement) + 1), $"),
            Indent = "        ",
            Lines = [indent(Indent, L) || L <- binary:split(Statement, ~"\n", [global])],
            [$~, Quotes, $\n, lists:join($\n, Lines), $\n, Indent, Quotes]
    end.

indent(_Indent, <<>>) -> <<>>;
indent(Indent, Line) -> [Indent, Line].

longest_quote_run(Bin) ->
    case re:run(Bin, [$", $+], [global, {capture, first, index}]) of
        {match, Runs} -> lists:max([Len || [{_, Len}] <- Runs]);
        nomatch -> 0
    end.
