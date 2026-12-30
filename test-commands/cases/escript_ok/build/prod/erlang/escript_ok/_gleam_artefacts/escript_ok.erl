-module(escript_ok).
-compile([no_auto_import, nowarn_ignored, nowarn_unused_vars, nowarn_unused_function, nowarn_nomatch, inline]).
-export([main/0]).
-export_type([atom_/0]).

-type atom_() :: any().

-file("src/escript_ok.gleam", 4).
-spec main() -> nil.
main() ->
    io:format(~"Hello, Joe!\n"),
    nil.

