// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/io

pub fn main() {
  io.println("Hello from publishing_default_main!")
}

pub fn some_other_function() {
  "Hello, this is here so we don't trigger the name squatting check!"
}
