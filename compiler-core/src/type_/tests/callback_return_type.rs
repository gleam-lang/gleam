// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use crate::assert_module_error;

#[test]
fn nested_use_callbacks() {
    assert_module_error!(
        r#"
fn wibble(f: fn() -> a) -> a {
  f()
}

fn wobble(f: fn() -> a) -> a {
  f()
}

pub fn main() -> Int {
  use <- wibble()
  use <- wobble()
  "This is not an Int"
}
"#
    );
}

#[test]
fn callback_without_use() {
    assert_module_error!(
        r#"
fn wibble(f: fn() -> a) -> a {
  f()
}

pub fn main() -> Int {
  wibble(fn() { "This is not an Int" })
}
"#
    );
}

#[test]
fn type_variable_nested_in_return_type() {
    assert_module_error!(
        r#"
fn wibble(f: fn() -> a) -> List(a) {
  [f()]
}

pub fn main() -> List(Int) {
  use <- wibble()
  "This is not an Int"
}
"#
    );
}

#[test]
fn type_variable_in_other_argument() {
    assert_module_error!(
        r#"
fn wibble(default: a, f: fn() -> a) -> a {
  let _ = default
  f()
}

pub fn main() -> Int {
  use <- wibble("This is not an Int")
  "This is not an Int"
}
"#
    );
}

#[test]
fn annotated_callback() {
    assert_module_error!(
        r#"
fn wibble(f: fn() -> a) -> a {
  f()
}

pub fn main() -> Int {
  wibble(fn() -> String { todo })
}
"#
    );
}

#[test]
fn mismatch_outside_callback_type_variables() {
    assert_module_error!(
        r#"
fn try(result: Result(a, e), f: fn(a) -> Result(b, e)) -> Result(b, e) {
  case result {
    Ok(value) -> f(value)
    Error(error) -> Error(error)
  }
}

pub fn main() -> Result(Int, Nil) {
  let result: Result(Int, String) = Ok(1)
  use value <- try(result)
  Ok(value)
}
"#
    );
}

#[test]
fn mismatch_outside_callback_type_variable_in_tuple() {
    assert_module_error!(
        r#"
fn wibble(f: fn() -> a) -> #(a, String) {
  #(f(), "")
}

pub fn main() -> #(Int, Int) {
  use <- wibble()
  1
}
"#
    );
}

#[test]
fn nested_mismatch_outside_callback_type_variables() {
    assert_module_error!(
        r#"
fn wibble(f: fn() -> a) -> a {
  f()
}

fn try(result: Result(a, e), f: fn(a) -> Result(b, e)) -> Result(b, e) {
  case result {
    Ok(value) -> f(value)
    Error(error) -> Error(error)
  }
}

pub fn main() -> Result(Int, Nil) {
  let result: Result(Int, String) = Ok(1)
  use <- wibble()
  use value <- try(result)
  Ok(value)
}
"#
    );
}
