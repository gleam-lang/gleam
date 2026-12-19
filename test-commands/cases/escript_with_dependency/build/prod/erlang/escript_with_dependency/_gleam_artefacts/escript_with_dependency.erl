-module(escript_with_dependency).
-compile([no_auto_import, nowarn_ignored, nowarn_unused_vars, nowarn_unused_function, nowarn_nomatch, inline]).
-export([main/0]).

-file("src/escript_with_dependency.gleam", 6).
-spec main() -> nil.
main() ->
    _value = erlang:element(4, argv:load()),
    _value@1 = [],
    case _value =:= _value@1 of
        true ->
            nil;

        false ->
            erlang:error(#{
                gleam_error => assert,
                message => ~"Assertion failed.",
                file => ~"src/escript_with_dependency.gleam",
                module => ~"escript_with_dependency",
                function => ~"main",
                line => 8,
                kind => binary_operator,
                operator => '==',
                left => #{
                    kind => expression,
                    value => _value,
                    start => 172,
                    'end' => 193
                },
                right => #{
                    kind => literal,
                    value => _value@1,
                    start => 197,
                    'end' => 199
                },
                start => 165,
                'end' => 199,
                expression_start => 172
            })
    end,
    nil.

