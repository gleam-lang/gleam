// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2023 The Gleam contributors

import * as $project from "./project.mjs";

export function location() {
  return $project.Location$Location(
    globalThis.location.href,
    globalThis.location.origin,
    globalThis.location.protocol,
    globalThis.location.host,
    globalThis.location.hostname,
    globalThis.location.port,
    globalThis.location.pathname,
    globalThis.location.search,
    globalThis.location.hash,
  );
}
