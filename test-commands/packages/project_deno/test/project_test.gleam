// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

import project

pub fn main() {
  let location = project.location()
  assert "http://localhost:8080/" == location.href
  assert "http://localhost:8080" == location.origin
  assert "http:" == location.protocol
  assert "localhost:8080" == location.host
  assert "localhost" == location.hostname
  assert "8080" == location.port
  assert "/" == location.pathname
  assert "" == location.search
  assert "" == location.hash
}
