-module(rebar3_kura_sql).
-moduledoc """
Splits a file of PostgreSQL into the statements it holds.

A statement ends at a `;` that is outside a string literal (`'...'`, with
`''` inside it and backslash escapes in an `E'...'` string), a quoted
identifier (`"..."`), a dollar-quoted body (`$$...$$`, `$tag$...$tag$`) and
a comment. A function or `DO` body therefore stays one statement however
many `;` it holds.

Comments outside quoted text are dropped: a line that holds only a comment
goes with its line break, and a comment after code goes with the blanks
before it. A comment inside a dollar-quoted body is part of the body and
kept. Each statement is trimmed, and one that is empty once its comments
are gone is left out.

The input has to be PostgreSQL. A body that is not dollar-quoted would be
cut at its first `;`, so a statement is refused when, outside quoted text,
it holds `BEGIN ATOMIC`, it is a `CREATE TRIGGER` with a `BEGIN` body (the
SQLite form), its parentheses do not pair up (a `;` inside them, as in
`CREATE RULE ... DO (...; ...)`), or it is a lone `END`.
""".

-export([statements/1, code/1]).

-export_type([unterminated/0, error/0]).

-doc "What was opened and never closed.".
-type unterminated() :: string | identifier | dollar_quote | comment.

-doc "Why `Sql` cannot be split, and the line it happens on.".
-type error() ::
    {unterminated, unterminated(), pos_integer()}
    | {unsupported_body, pos_integer()}.

-record(st, {
    mode :: keep | blank,
    cur = [] :: [byte()],
    start = none :: binary() | none,
    done = [] :: [{binary(), binary() | none}]
}).

-define(BLANK(C), (C =:= $\s orelse C =:= $\t orelse C =:= $\n orelse C =:= $\r)).

-doc """
The statements in `Sql`, in order, without their `;`.

Returns `{error, {unterminated, What, Line}}` when a quote or a block
comment opened on `Line` is never closed, and
`{error, {unsupported_body, Line}}` for a statement starting on `Line`
that would be cut inside its body.

```erlang
1> rebar3_kura_sql:statements(~"CREATE TABLE a (x int); INSERT INTO a VALUES (1);").
{ok,[<<"CREATE TABLE a (x int)">>,<<"INSERT INTO a VALUES (1)">>]}
2> rebar3_kura_sql:statements(~"SELECT 'open").
{error,{unterminated,string,1}}
```
""".
-spec statements(binary()) -> {ok, [binary()]} | {error, error()}.
statements(Sql) ->
    case scan(Sql, #st{mode = keep}) of
        {ok, Found} ->
            case [Start || {Statement, Start} <- Found, unsupported(blank(Statement))] of
                [] -> {ok, [Statement || {Statement, _} <- Found]};
                [Start | _] -> {error, {unsupported_body, line(Sql, Start)}}
            end;
        {error, What, At} ->
            {error, {unterminated, What, line(Sql, At)}}
    end.

-doc """
The statements as `statements/1` returns them, with the text inside each
string, quoted identifier and dollar-quoted body taken out and its quotes
left: `'a; b'` reads `''` and `$$ ... $$` reads `$$$$`. What remains is the
statement's own code, to search for a keyword.

```erlang
1> rebar3_kura_sql:code(~"SELECT 'a; b' FROM t").
{ok,[<<"SELECT '' FROM t">>]}
```
""".
-spec code(binary()) -> {ok, [binary()]} | {error, error()}.
code(Sql) ->
    case statements(Sql) of
        {ok, Statements} -> {ok, [blank(S) || S <- Statements]};
        {error, _} = Error -> Error
    end.

blank(Statement) ->
    case scan(Statement, #st{mode = blank}) of
        {ok, Parts} -> iolist_to_binary(lists:join(~" ", [P || {P, _} <- Parts]));
        {error, _, _} -> Statement
    end.

unsupported(Code) ->
    Patterns = [
        ~"\\bBEGIN\\s+ATOMIC\\b",
        ~"(?s)^CREATE\\s+(?:OR\\s+REPLACE\\s+)?(?:(?:TEMP|TEMPORARY|CONSTRAINT)\\s+)?TRIGGER\\b.*\\bBEGIN\\b",
        ~"\\AEND\\z"
    ],
    lists:any(fun(P) -> re:run(Code, P, [caseless, {capture, none}]) =:= match end, Patterns) orelse
        not balanced(Code, 0).

balanced(<<$(, Rest/binary>>, Depth) -> balanced(Rest, Depth + 1);
balanced(<<$), _/binary>>, 0) -> false;
balanced(<<$), Rest/binary>>, Depth) -> balanced(Rest, Depth - 1);
balanced(<<_, Rest/binary>>, Depth) -> balanced(Rest, Depth);
balanced(<<>>, Depth) -> Depth =:= 0.

line(_Sql, none) ->
    1;
line(Sql, At) ->
    Consumed = binary:part(Sql, 0, byte_size(Sql) - byte_size(At)),
    length(binary:matches(Consumed, ~"\n")) + 1.

-spec scan(binary(), #st{}) ->
    {ok, [{binary(), binary() | none}]} | {error, unterminated(), binary()}.
scan(<<>>, St) ->
    {ok, lists:reverse((finish(St))#st.done)};
scan(<<$;, Rest/binary>>, St) ->
    scan(Rest, finish(St));
scan(<<"--", Rest/binary>>, St) ->
    comment(skip_line(Rest), St);
scan(<<"/*", Rest/binary>> = At, St) ->
    case skip_block(Rest, 1) of
        {ok, Rest1} -> comment(Rest1, St);
        error -> {error, comment, At}
    end;
scan(<<C, Rest/binary>>, #st{start = none, cur = Cur} = St) when ?BLANK(C) ->
    scan(Rest, St#st{cur = [C | Cur]});
scan(At, #st{start = none} = St) ->
    scan(At, St#st{start = At});
scan(<<$', Rest/binary>> = At, #st{cur = Cur} = St) ->
    quoted(Rest, $', escape_string(Cur), At, string, St);
scan(<<$", Rest/binary>> = At, St) ->
    quoted(Rest, $", false, At, identifier, St);
scan(<<$$, _/binary>> = At, #st{cur = Cur} = St) ->
    case dollar_tag(At, Cur) of
        {ok, Tag} ->
            TagLen = byte_size(Tag),
            <<_:TagLen/binary, Body/binary>> = At,
            case binary:match(Body, Tag) of
                {Pos, Len} ->
                    <<Inner:Pos/binary, _:Len/binary, Rest/binary>> = Body,
                    scan(Rest, push([Tag, kept(St, Inner), Tag], St));
                nomatch ->
                    {error, dollar_quote, At}
            end;
        none ->
            <<_, Rest/binary>> = At,
            scan(Rest, St#st{cur = [$$ | Cur]})
    end;
scan(<<C, Rest/binary>>, #st{cur = Cur} = St) ->
    scan(Rest, St#st{cur = [C | Cur]}).

quoted(Bin, Quote, Backslash, At, What, #st{cur = Cur} = St) ->
    case copy_quoted(Bin, Quote, Backslash, []) of
        {ok, Rest, Text} when St#st.mode =:= keep -> scan(Rest, St#st{cur = Text ++ [Quote | Cur]});
        {ok, Rest, _Text} -> scan(Rest, St#st{cur = [Quote, Quote | Cur]});
        error -> {error, What, At}
    end.

kept(#st{mode = keep}, Text) -> Text;
kept(#st{mode = blank}, _Text) -> <<>>.

push(IoData, #st{cur = Cur} = St) ->
    St#st{cur = lists:reverse(binary_to_list(iolist_to_binary(IoData)), Cur)}.

-spec copy_quoted(binary(), byte(), boolean(), [byte()]) -> {ok, binary(), [byte()]} | error.
copy_quoted(<<Q, Q, Rest/binary>>, Q, Backslash, Cur) ->
    copy_quoted(Rest, Q, Backslash, [Q, Q | Cur]);
copy_quoted(<<Q, Rest/binary>>, Q, _Backslash, Cur) ->
    {ok, Rest, [Q | Cur]};
copy_quoted(<<$\\, C, Rest/binary>>, Q, true, Cur) ->
    copy_quoted(Rest, Q, true, [C, $\\ | Cur]);
copy_quoted(<<C, Rest/binary>>, Q, Backslash, Cur) ->
    copy_quoted(Rest, Q, Backslash, [C | Cur]);
copy_quoted(<<>>, _Q, _Backslash, _Cur) ->
    error.

%% E'...' takes backslash escapes, so \' does not end it. The E has to start
%% a token: in `name'` or `TABLE'` it is the end of a word.
escape_string([E | Before]) when E =:= $E; E =:= $e ->
    case Before of
        [] -> true;
        [B | _] -> not ident_char(B)
    end;
escape_string(_Cur) ->
    false.

%% A $ inside a word (`a$b`) or before a digit (`$1`) does not open a body.
dollar_tag(At, Cur) ->
    case Cur of
        [B | _] ->
            case ident_char(B) of
                true -> none;
                false -> match_tag(At)
            end;
        [] ->
            match_tag(At)
    end.

match_tag(At) ->
    case
        re:run(At, ~"^\\$(?:[A-Za-z_\\x80-\\xff][A-Za-z0-9_\\x80-\\xff]*)?\\$", [
            {capture, first, binary}
        ])
    of
        {match, [Tag]} -> {ok, Tag};
        nomatch -> none
    end.

ident_char(C) ->
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
        (C >= $0 andalso C =< $9) orelse C =:= $_ orelse C =:= $$ orelse C >= 128.

skip_line(Bin) ->
    case binary:match(Bin, ~"\n") of
        {Pos, 1} -> binary:part(Bin, Pos, byte_size(Bin) - Pos);
        nomatch -> <<>>
    end.

%% Block comments nest in PostgreSQL.
skip_block(<<"*/", Rest/binary>>, 1) -> {ok, Rest};
skip_block(<<"*/", Rest/binary>>, Depth) -> skip_block(Rest, Depth - 1);
skip_block(<<"/*", Rest/binary>>, Depth) -> skip_block(Rest, Depth + 1);
skip_block(<<_, Rest/binary>>, Depth) -> skip_block(Rest, Depth);
skip_block(<<>>, _Depth) -> error.

comment(Rest, #st{cur = Cur} = St) ->
    {Cur1, Rest1} = drop_comment(Cur, Rest),
    scan(Rest1, St#st{cur = Cur1}).

drop_comment(Cur, Rest) ->
    Code = drop_blanks(Cur),
    case {line_start(Code), blank_to_line_end(Rest)} of
        {true, {ok, Rest1}} -> {Code, Rest1};
        {false, {ok, _}} -> {Code, Rest};
        {_, error} -> {[$\s | Code], Rest}
    end.

drop_blanks([C | Rest]) when C =:= $\s; C =:= $\t -> drop_blanks(Rest);
drop_blanks(Cur) -> Cur.

line_start([]) -> true;
line_start([$\n | _]) -> true;
line_start(_) -> false.

blank_to_line_end(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t -> blank_to_line_end(Rest);
blank_to_line_end(<<$\n, Rest/binary>>) -> {ok, Rest};
blank_to_line_end(<<>>) -> {ok, <<>>};
blank_to_line_end(_) -> error.

finish(#st{cur = Cur, start = Start, done = Done} = St) ->
    Done1 =
        case string:trim(list_to_binary(lists:reverse(Cur))) of
            <<>> -> Done;
            Statement when is_binary(Statement) -> [{Statement, Start} | Done]
        end,
    St#st{cur = [], start = none, done = Done1}.
