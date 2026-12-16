// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

/// This tests that a project with a default readme doesn't get published.
///
pub fn main() -> Nil {
  Nil
}

pub fn greeting() {
  "Hello from no_readme!"
}

pub fn first_line() {
  "Here we have some additional code so that this is not mistaken"
}

pub fn second_line() {
  "for a default main project, that would be rejected as well!"
}
