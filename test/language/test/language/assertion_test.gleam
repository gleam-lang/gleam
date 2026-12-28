// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

pub fn let_assert_ok_discard_test() {
  let result = {
    let x = ok_one()
    let assert Ok(_) = x
  }
  assert Ok(1) == result
}

pub fn let_assert_ok_bind_test() {
  let x = ok_one()
  let assert Ok(x) = x
  assert 1 == x
}

// https://github.com/gleam-lang/gleam/issues/6603
pub fn let_assert_nested_non_empty_list_test() {
  let x = Ok([1])
  let assert Ok([_, ..]) = x
}

fn ok_one() -> Result(Int, a) {
  Ok(1)
}
