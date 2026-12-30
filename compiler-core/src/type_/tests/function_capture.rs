// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2024 The Gleam contributors

use crate::assert_module_infer;

// https://github.com/gleam-lang/gleam/issues/6597
#[test]
fn bug_6597() {
    assert_module_infer!(
        r#"
fn adder() {
  fn(a, b) { a + b }
}

pub fn main() {
  let tmp = 1
  let add_one = adder()(tmp, _)
  add_one(2)
}
        "#,
        vec![("main", "fn() -> Int")],
    );
}
