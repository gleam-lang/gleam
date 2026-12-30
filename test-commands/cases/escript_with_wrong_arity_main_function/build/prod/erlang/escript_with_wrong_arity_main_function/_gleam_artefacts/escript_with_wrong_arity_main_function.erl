-module(escript_with_wrong_arity_main_function).
-compile([no_auto_import, nowarn_ignored, nowarn_unused_vars, nowarn_unused_function, nowarn_nomatch, inline]).
-export([main/1]).

-file("src/escript_with_wrong_arity_main_function.gleam", 5).
-spec main(list(binary())) -> nil.
main(Stuff) ->
    echo(Stuff, nil, ~"src/escript_with_wrong_arity_main_function.gleam", 6),
    nil.

echo(Value, Message, Filepath, Line) ->
    StringLine = erlang:integer_to_list(Line),
    StringValue = echo@inspect(Value),
    StringMessage = case Message of
        nil ->
            ~"";

        M ->
            [~" ", M]
    end,
    Grey = ~"\e[90m",
    ResetColour = ~"\e[39m",
    io:put_chars(standard_error, [Grey, Filepath, ~":", StringLine, ResetColour, StringMessage, ~"\n", StringValue, ~"\n"]),
    Value.

echo@inspect(Value) ->
    case Value of
        nil ->
            ~"Nil";

        true ->
            ~"True";

        false ->
            ~"False";

        Int when erlang:is_integer(Int) ->
            erlang:integer_to_list(Int);

        Float when erlang:is_float(Float) ->
            io_lib_format:fwrite_g(Float);

        Binary when erlang:is_binary(Binary) ->
            inspect@binary(Binary);

        Bits when erlang:is_bitstring(Bits) ->
            inspect@bit_array(Bits);

        Atom when erlang:is_atom(Atom) ->
            inspect@atom(Atom);

        List when erlang:is_list(List) ->
            inspect@list(List);

        Map when erlang:is_map(Map) ->
            inspect@map(Map);

        Record when erlang:is_tuple(Record) andalso (erlang:is_atom(erlang:element(1, Record)) andalso ((erlang:element(1, Record) =/= false) andalso ((erlang:element(1, Record) =/= true) andalso (erlang:element(1, Record) =/= nil)))) ->
            inspect@record(Record);

        Tuple when erlang:is_tuple(Tuple) ->
            inspect@tuple(Tuple);

        Function when erlang:is_function(Function) ->
            inspect@function(Function);

        Any ->
            [~"//erl(", io_lib:format(~"~p", [Any]), ~")"]
    end.

inspect@bit_array(Bits) ->
    Pieces = inspect@bit_array_pieces(Bits, []),
    Inner = lists:join(~", ", lists:reverse(Pieces)),
    [~"<<", Inner, ~">>"].

inspect@bit_array_pieces(Bits, Acc) ->
    case Bits of
        <<>> ->
            Acc;

        <<Byte, Rest/bitstring>> ->
            inspect@bit_array_pieces(Rest, [erlang:integer_to_binary(Byte) | Acc]);

        _ ->
            Size = erlang:bit_size(Bits),
            <<RemainingBits:Size>> = Bits,
            SizeString = [~":size(", erlang:integer_to_binary(Size), ~")"],
            Piece = [erlang:integer_to_binary(RemainingBits), SizeString],
            [Piece | Acc]
    end.

inspect@binary(Binary) ->
    case inspect@maybe_utf8_string(Binary, <<>>) of
        {ok, InspectedUtf8String} ->
            InspectedUtf8String;

        {error, not_a_utf8_string} ->
            Segments = lists:map(fun erlang:integer_to_list/1, binary:bin_to_list(Binary)),
            [~"<<", lists:join(~", ", Segments), ~">>"]
    end.

inspect@atom(Atom) ->
    Binary = erlang:atom_to_binary(Atom),
    case inspect@maybe_gleam_atom(Binary, none, <<>>) of
        {ok, Inspected} ->
            Inspected;

        {error, _} ->
            [~"atom.create(\"", Binary, ~"\")"]
    end.

inspect@list(List) ->
    case inspect@list_loop(List, true) of
        {charlist, _} ->
            [~"charlist.from_string(\"", erlang:list_to_binary(List), ~"\")"];

        {proper, Elements} ->
            [~"[", Elements, ~"]"];

        {improper, Elements} ->
            [~"//erl([", Elements, ~"])"]
    end.

inspect@map(Map) ->
    Fields = lists:map(fun(Entry) ->
        {Key, Value} = Entry,
        [~"#(", echo@inspect(Key), ~", ", echo@inspect(Value), ~")"]
    end, maps:to_list(Map)),
    [~"dict.from_list([", lists:join(~", ", Fields), ~"])"].

inspect@record(Record) ->
    Tuple = erlang:tuple_to_list(Record),
    [Atom | ArgsList] = Tuple,
    case inspect@maybe_gleam_atom(Atom, none, <<>>) of
        {ok, Tag} ->
            Args = lists:join(~", ", lists:map(fun echo@inspect/1, ArgsList)),
            [Tag, ~"(", Args, ~")"];

        _ ->
            inspect@tuple(Tuple)
    end.

inspect@tuple(Tuple) ->
    case Tuple of
        _ when erlang:is_tuple(Tuple) ->
            inspect@tuple(erlang:tuple_to_list(Tuple));

        _ ->
            Elements = lists:map(fun echo@inspect/1, Tuple),
            [~"#(", lists:join(~", ", Elements), ~")"]
    end.

inspect@function(Function) ->
    {arity, Arity} = erlang:fun_info(Function, arity),
    ArgsAsciiCodes = lists:seq(97, 97 + (Arity - 1)),
    Args = lists:join(~", ", lists:map(fun(Arg) ->
        <<Arg>>
    end, ArgsAsciiCodes)),
    [~"//fn(", Args, ~") { ... }"].

inspect@maybe_utf8_string(Binary, Acc) ->
    case Binary of
        <<>> ->
            {ok, [~"\"", Acc, ~"\""]};

        <<First/utf8, Rest/binary>> ->
            Escaped = inspect@escape_grapheme(First),
            inspect@maybe_utf8_string(Rest, <<Acc/binary, Escaped/binary>>);

        _ ->
            {error, not_a_utf8_string}
    end.

inspect@escape_grapheme(Char) ->
    case Char of
        34 ->
            ~"\\\"";

        92 ->
            ~"\\\\";

        13 ->
            ~"\\r";

        10 ->
            ~"\\n";

        9 ->
            ~"\\t";

        12 ->
            ~"\\f";

        X when (X > 126) andalso (X < 160) ->
            inspect@convert_to_u(X);

        X when X < 32 ->
            inspect@convert_to_u(X);

        Other ->
            <<Other/utf8>>
    end.

inspect@convert_to_u(Code) ->
    erlang:list_to_binary(io_lib:format(~"\\u{~4.16.0B}", [Code])).

inspect@list_loop(List, Ascii) ->
    case List of
        [] ->
            {proper, []};

        [First] when Ascii andalso (erlang:is_integer(First) andalso ((First >= 32) andalso (First =< 126))) ->
            {charlist, nil};

        [First] ->
            {proper, [echo@inspect(First)]};

        [First | Rest] when erlang:is_list(Rest) ->
            StillAscii = Ascii andalso (erlang:is_integer(First) andalso ((First >= 32) andalso (First =< 126))),
            {Kind, Inspected} = inspect@list_loop(Rest, StillAscii),
            {Kind, [echo@inspect(First), ~", " | Inspected]};

        [First | ImproperRest] ->
            {improper, [echo@inspect(First), ~" | ", echo@inspect(ImproperRest)]}
    end.

inspect@maybe_gleam_atom(Atom, PrevChar, Acc) ->
    case {Atom, PrevChar} of
        _ when erlang:is_atom(Atom) ->
            Binary = erlang:atom_to_binary(Atom),
            inspect@maybe_gleam_atom(Binary, PrevChar, Acc);

        {<<>>, none} ->
            {error, nil};

        {<<First, _/binary>>, none} when (First > 47) andalso (First < 58) ->
            {error, nil};

        {<<"_", _/binary>>, none} ->
            {error, nil};

        {<<"_">>, _} ->
            {error, nil};

        {<<"_", _/binary>>, 95} ->
            {error, nil};

        {<<First, _/binary>>, _} when not (((First > 96) andalso (First < 123)) orelse ((First == 95) orelse ((First > 47) andalso (First < 58)))) ->
            {error, nil};

        {<<First, Rest/binary>>, none} ->
            inspect@maybe_gleam_atom(Rest, First, <<Acc/binary, (inspect@uppercase(First))>>);

        {<<"_", Rest/binary>>, _} ->
            inspect@maybe_gleam_atom(Rest, 95, Acc);

        {<<First, Rest/binary>>, 95} ->
            inspect@maybe_gleam_atom(Rest, First, <<Acc/binary, (inspect@uppercase(First))>>);

        {<<First, Rest/binary>>, _} ->
            inspect@maybe_gleam_atom(Rest, First, <<Acc/binary, First>>);

        {<<>>, _} ->
            {ok, Acc};

        _ ->
            erlang:throw({gleam_error, echo, Atom, PrevChar, Acc})
    end.

inspect@uppercase(X) ->
    X - 32.

