<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2020 The Gleam contributors
-->

# Changelog

## Unreleased

### Compiler

- The compiler will now show "Unused variable" warning for each of alternative
  patterns.
  ([Andrey Kozhev](https://github.com/ankddev))

- The compiler is now fault tolerant when providing an error for a redundant list
  prepend like `[..wobble]`.
  ([0xda157](https://github.com/0xda157))

- The compiler now records the absolute path of their original Gleam source file
  in their compile info, so debuggers and other BEAM tools can find it.
  ([John Downey](https://github.com/jtdowney))

- The compile now emits nicer error messages when one forgets to put a comma in
  between the fields of record declarations. For example this piece of code:

  ```gleam
  pub type User {
    User(
      name: String
      //          ^ record fields are separated by commas, we've forgotten one
      //            here!
      email: String
    )
  }
  ```

  Will produce the following error message, pointing to where the comma is
  expected:

  ```
  error: Syntax error
    ┌─ /Users/giacomocavalieri/Desktop/prova/src/prova.gleam:6:7
    │
  3 │       name: String
    │                   - Did you forget a `,` here?
    ·
  6 │       email: String
    │       ^^^^^ I was not expecting this

  Found a name, expected one of:
  - `)`
  - `,`
  ```

  ([Giacomo Cavalieri](https://github.com/giacomocavalieri))

- The inference of tuple access is now fault tolerant, meaning that an error
  with a tuple index will not stop the language server from providing code
  actions and hover hints for the accessed value.
  ([Giacomo Cavalieri](https://github.com/giacomocavalieri))

- The compiler now ignores the `ERL_AFLAGS`, `ERL_FLAGS`, and `ERL_ZFLAGS`
  environment variables when compiling Erlang code, so flags meant for running
  your application no longer affect compilation.
  ([John Downey](https://github.com/jtdowney))

- The compiler's analysis of code that uses constants has been optimised. This
  code will now compile faster and use less memory to compile for each constant
  used.
  ([Alistair Smith](https://github.com/alii))

- The compiler now represents type aliases with `TypeIdentity` in addition to `type_` to show the new declaration module and declaration name, which fixes an earlier error where when renaming, `reference_for_ast_node` would return the original declaration of the unaliased type.
  ([Colm Rafferty](https://github.com/colmjr))
- The compiler now generates slightly smaller code for tail-recursive functions
  JavaScript target.
  ([rebecca](https://tangled.org/becca.monster))

### Build tool

### Language server

- The language server will now offer "Discard unused variable" on each of
  alternative patterns.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language now offers a code action to undiscard discarded variables to fix
  invalid code:

  ```gleam
  pub fn greet(_name: String) {
    io.println(name)
  }
  ```

  Using `name` here produces an error: the `_name` argument is discarded!
  Triggering the code action on `name` will automatically change `_name` to
  `name`.
  ([Giacomo Cavalieri](https://github.com/giacomocavalieri))

- The "merge case branches" code action can now merge branches defining
  different variables:

  ```gleam
  pub fn is_scatterplot(plot: Plot) -> Bool {
    case plot {
      Scatterplot(points:) -> todo

      // If we try and merge all the branches below:
      Line(points:) -> todo
      VerticalBars(bars:) -> todo
      HeatMap(squares:) -> todo
      HorizontalBand(from:, to:) -> todo
    }
  }
  ```

  The variables that are not shared by all branches will be automatically
  ignored to produce valid Gleam code. In the example above, this is what the
  code would look like:

  ```gleam
  pub fn is_scatterplot(plot: Plot) -> Bool {
    case plot {
      Scatterplot(points:) -> todo

      // If we try and merge all the branches below:
      Line(points: _)
      | VerticalBars(bars: _)
      | HeatMap(squares: _)
      | HorizontalBand(from: _, to: _) -> todo
    }
  }
  ```

  ([Giacomo Cavalieri](https://github.com/giacomocavalieri))

- The language server now allows to find references of `echo`. For example,

  ```gleam
  pub fn wibble(woo) {
    echo woo
  //^^^^
    echo wobble(woo)
  //^^^^
  }

  pub fn wobble(woo) {
    echo woo
  //^^^^
  }
  ```

  When triggering on any of denoted places, it will show all usages.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language server now allows to highlight all `echo` in file. For example,

  ```gleam
  pub fn wibble(woo) {
    echo woo
  //^^^^
    echo wobble(woo)
  //^^^^
  }

  pub fn wobble(woo) {
    echo woo
  //^^^^
  }
  ```

  If this feature is enabled in your editor, hovering any of denoted places will
  highlight all of them.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language server now allows to find references of `todo`. For example,

  ```gleam
  pub const wubble = todo
  //                 ^^^^

  pub fn wibble() {
    todo as "unimplemented yet"
  //^^^^^^^^^^^^^^^^^^^^^^^^^^^
  }

  pub fn empty() {}
  //^^^^^^^^^^^^ Empty functions are shown too!

  pub fn block() {
    {}
  //^^ And empty blocks too!
  }
  ```

  When triggering on any of denoted places, it will show all usages.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language server now allows to highlight all `todo` in file. For example,

  ```gleam
  pub const wubble = todo
  //                 ^^^^

  pub fn wibble() {
    todo as "unimplemented yet"
  //^^^^^^^^^^^^^^^^^^^^^^^^^^^
  }

  pub fn empty() {}
  //^^^^^^^^^^^^ Empty functions are highlighted too!

  pub fn block() {
    {}
  //^^ And empty blocks too!
  }
  ```

  If this feature is enabled in your editor, hovering any of denoted places will
  highlight all of them.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language server now allows to find references of `panic`. For example,

  ```gleam
  pub fn wibble() {
    panic
  //^^^^^
  }

  pub fn wobble() {
    panic as "unimplemented"
  //^^^^^^^^^^^^^^^^^^^^^^^^
  }
  ```

  When triggering on any of denoted places, it will show all usages.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language server now allows to highlight all `panic` in file. For example,

  ```gleam
  pub fn wibble() {
    panic
  //^^^^^
  }

  pub fn wobble() {
    panic as "unimplemented"
  //^^^^^^^^^^^^^^^^^^^^^^^^
  }
  ```

  If this feature is enabled in your editor, hovering any of denoted places will
  highlight all of them.
  ([Andrey Kozhev](https://github.com/ankddev))

- The language server can now offer a "Remove redundant list prepend" code
  action, for example:

  ```gleam
  const wibble = [1, 2]
  const wobble = [..wibble]
               // ^^^^^^^^ Trigger code action here
  ```

  becomes

  ```gleam
  const wibble = [1, 2]
  const wobble = wibble
  ```

  ([0xda157](https://github.com/0xda157))

- Previously, running the "Generate to-JSON function" code action on
  an `Option` type would have generated something like this:

  ```gleam
  #("wibble", case wibble {
    option.None -> json.null()
    option.Some(value) -> json.int(value)
  })
  ```

  Now, it generates:

  ```gleam
  #("wibble", json.nullable(wibble, json.int))
  ```

  ([Lucy McPhail](https://github.com/lucymcphail))

- The language server now offers a new code action to extract a group of fields
  from a custom type variant into a new type. For example:

  ```gleam
  pub type NewsPost {
    NewsPost(
      title: String,
      subtitle: String,
      published: calendar.Date,
      author_name: String,
    //^^^^^^^^^^^^^^^^^^^^
      author_url: String,
    //^^^^^^^^^^^^^^^^^^^ Trigger code action on these fields
    )
  }
  ```

  Becomes:

  ```gleam
  pub type NewsPost {
    NewsPost(
      title: String,
      subtitle: String,
      published: calendar.Date,
      author: Author,
    )
  }

  pub type Author {
    Author(name: String, url: String)
  }
  ```

  ([Surya Rose](https://github.com/GearsDatapacks))

- The language server now offers autocompletion for the `@deprecated`,
  `@external`, and `@internal` attribute names.
  ([Max Wilhelmsson](https://github.com/Maoxen))

- The language server will now stop analysing packages when all Gleam files
  from the package have been closed, freeing used memory and clearing any
  remaining diagnostics.
  ([TrippleCCC](https://github.com/TrippleCCC))

- The language server's "Generate type" code action now places generated
  types below the location of the "Unknown type" error for type aliases
  and custom types, and above for functions and constants. For example:

  ```gleam
  type Wibble {
    Wibble(Wobble(Int))
        // ^^^^^^^^^^^ Trigger code action here
  }
  ```

  becomes

  ```gleam
  type Wibble {
    Wibble(Wobble)
  }

  type Wobble(a)
  ```

  whereas

  ```gleam
  fn wibble(argument: Wobble(Int)) {
                   // ^^^^^^^^^^^ Trigger code action here
    todo
  }
  ```

  becomes

  ```gleam
  type Wobble(a)

  fn wibble(argument: Wobble(Int)) {
    todo
  }
  ```

  ([Oscar Stevens](https://github.com/ostev))

- The language server now reacts correctly to renaming types
  in other modules by adding aliases to each instance.
  For example:
  ```gleam
  import other.{type T}

  pub fn id(x: T) -> T {
    x
  }
  ```
  where in module `other`:
  ```gleam
  pub type T = Int
  ```
  renaming T to Renamed any place that T is enumerated:
  ```gleam
  import other.{type T as Renamed}

  pub fn id(x: Renamed) -> Renamed {
    x
  }
  ```
  ([Colm Rafferty](https://github.com/colmjr))
- The language server now offers to remove an unqualified import when hovering
  over the import. For example:

  ```gleam
  import gleam/option.{type Option, Some}
                         // ^^^^^^ Trigger "Remove unqualified import of Option" here

  pub fn wibble() -> Option(Int) {
    Some(1)
  }
  ```

  becomes

  ```gleam
  import gleam/option.{Some}

  pub fn wibble() -> option.Option(Int) {
    Some(1)
  }
  ```

  ([0xda157](https://github.com/0xda157))

### Formatter

### Bug fixes
