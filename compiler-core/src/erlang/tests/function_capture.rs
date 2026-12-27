// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use crate::assert_erl;

#[test]
fn captured_add() {
    assert_erl!(
        r#"
pub fn add(x, y) {
    x + y
}
pub fn main() {
    let add_one = add(_, 1)
    let one = add_one(0)
}"#,
    );
}

#[test]
fn captured_lambda() {
    assert_erl!(
        r#"
pub fn main() {
  let func = fn() {
    fn(x) { x }
  }
  let f = func()(_)

  f(0)
}"#,
    );
}

#[test]
fn captured_tuple() {
    assert_erl!(
        r#"
pub fn main() {
  let func = fn() {
    #(Nil, fn(x, y, z) { x + y + z })
  }
  let f = func().1(1, _, 2)

  f(0)
}"#,
    );
}

#[test]
fn captured_fieldaccess() {
    assert_erl!(
        r#"
pub type A(a) {
  A(f: fn(a) -> a)
}
pub fn main() {
  let func = fn() {
    A(fn(x) { x })
  }
  let f = func().f(_)

  f(0)
}"#,
    );
}

#[test]
fn capture_does_not_collide_with_tmp_variable_0() {
    assert_erl!(
        r#"
pub fn main() {
  let func = fn() {
    fn(x) { x }
  }
  let tmp = func()(_)

  tmp(0)
}"#,
    );
}

#[test]
fn capture_does_not_collide_with_tmp_variable_1() {
    assert_erl!(
        r#"
pub fn main() {
  let tmp = fn() {
    fn(x) { x }
  }
  let f = tmp()(_)

  f(0)
}"#,
    );
}

#[test]
fn capture_does_not_collide_with_tmp_variable_2() {
    assert_erl!(
        r#"
pub fn main() {
  let tmp = fn(x, y) { x + y }
  let func = fn() { tmp }
  let tmp = func()(1, _)

  tmp(2)
}"#,
    );
}

// https://github.com/gleam-lang/gleam/issues/6597
#[test]
fn bug_6597() {
    assert_erl!(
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
    );
}
