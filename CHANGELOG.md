<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2020 The Gleam contributors
-->

# Changelog

## Unreleased

### Compiler

### Build tool

### Language server

- The language server now offers to generate a function when hovering over a
  `todo` who's type is a function. For example:

  ```gleam
  type Wibble {
    Wibble(wib: fn(Float) -> Int)
  }

  const wibble = Wibble(wib: todo)
                          // ^^^^ Trigger "Generate function" here
  ```

  becomes

  ```gleam
  type Wibble {
    Wibble(wib: fn(Float) -> Int)
  }

  const wibble = Wibble(wib:)

  fn wib(float: Float) -> Int {
    todo
  }
  ```

  ([0xda157](https://github.com/0xda157))

### Formatter

### Bug fixes
