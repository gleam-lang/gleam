<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2020 The Gleam contributors
-->

# Changelog

## Unreleased

### Compiler

### Build tool

### Language server

- Added a new code action to wrap an expression in `Ok` or `Error` when the
  expected type is `Result` and the given type matches the type contained by
  `Ok` or the `Error`, respectively. For example:

  ```gleam
  fn wibble() -> Result(String, Nil) {
    "Hello Joe!"
  //^^^^^^^^^^^^ Trigger code action here
  }
  ```

  becomes

  ```gleam
  fn wibble() -> Result(String, Nil) {
    Ok("Hello Joe!")
  }
  ```

  ([Hari Mohan](https://github.com/seafoamteal) and [0xda157](https://github.com/0xda157))

### Formatter

### Bug fixes
