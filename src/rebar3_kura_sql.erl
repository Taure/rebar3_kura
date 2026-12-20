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
""".

-export([statements/1]).

-export_type([unterminated/0]).

-doc "What was opened and never closed.".
-type unterminated() :: string | identifier | dollar_quote | comment.

-doc """
The statements in `Sql`, in order, without their `;`.

Returns `{error, {unterminated, What, Line}}` when a quote or a block
comment opened on `Line` is never closed.
""".
-spec statements(binary()) ->
    {ok, [binary()]} | {error, {unterminated, unterminated(), pos_integer()}}.
statements(Sql) ->
    case scan(Sql, [], []) of
        {ok, Statements} ->
            {ok, Statements};
        {error, What, Rest} ->
            Consumed = binary:part(Sql, 0, byte_size(Sql) - byte_size(Rest)),
            {error, {unterminated, What, length(binary:matches(Consumed, ~"\n")) + 1}}
    end.

-spec scan(binary(), [byte()], [binary()]) ->
    {ok, [binary()]} | {error, unterminated(), binary()}.
scan(<<>>, Cur, Done) ->
    {ok, lists:reverse(finish(Cur, Done))};
scan(<<$;, Rest/binary>>, Cur, Done) ->
    scan(Rest, [], finish(Cur, Done));
scan(<<"--", Rest/binary>>, Cur, Done) ->
    {Cur1, Rest1} = drop_comment(Cur, skip_line(Rest)),
    scan(Rest1, Cur1, Done);
scan(<<"/*", Rest/binary>> = At, Cur, Done) ->
    case skip_block(Rest, 1) of
        {ok, Rest1} ->
            {Cur1, Rest2} = drop_comment(Cur, Rest1),
            scan(Rest2, Cur1, Done);
        error ->
            {error, comment, At}
    end;
scan(<<$', Rest/binary>> = At, Cur, Done) ->
    quoted(Rest, $', escape_string(Cur), [$' | Cur], Done, At, string);
scan(<<$", Rest/binary>> = At, Cur, Done) ->
    quoted(Rest, $", false, [$" | Cur], Done, At, identifier);
scan(<<$$, _/binary>> = At, Cur, Done) ->
    case dollar_tag(At, Cur) of
        {ok, Tag} ->
            Body = binary:part(At, byte_size(Tag), byte_size(At) - byte_size(Tag)),
            case binary:match(Body, Tag) of
                {Pos, Len} ->
                    Quoted = binary:part(At, 0, byte_size(Tag) + Pos + Len),
                    Rest = binary:part(Body, Pos + Len, byte_size(Body) - Pos - Len),
                    scan(Rest, lists:reverse(binary_to_list(Quoted), Cur), Done);
                nomatch ->
                    {error, dollar_quote, At}
            end;
        none ->
            <<_, Rest/binary>> = At,
            scan(Rest, [$$ | Cur], Done)
    end;
scan(<<C, Rest/binary>>, Cur, Done) ->
    scan(Rest, [C | Cur], Done).

quoted(Bin, Quote, Backslash, Cur, Done, At, What) ->
    case copy_quoted(Bin, Quote, Backslash, Cur) of
        {ok, Rest, Cur1} -> scan(Rest, Cur1, Done);
        error -> {error, What, At}
    end.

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

%% A comment alone on its line goes with the line. One after code leaves the
%% code and the line break; one between two tokens leaves a space.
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

finish(Cur, Done) ->
    case string:trim(list_to_binary(lists:reverse(Cur))) of
        <<>> -> Done;
        Statement when is_binary(Statement) -> [Statement | Done]
    end.
