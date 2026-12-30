// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

pub fn main() {
  assert identity(1) == 1 as "passing assertion"
  assert identity(2) == 1 as "failing assertion"
}

fn identity(x: something) -> something {
  x
}
