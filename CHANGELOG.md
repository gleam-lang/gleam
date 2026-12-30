<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2020 The Gleam contributors
-->

# Changelog

## Unreleased

### Compiler

### Build tool

### Language server

- The langauge server now offers to apply a function to each clause of a `case`
  individually, when exactly one of the function's arguments is a `case`
  expression. For example:

  ```gleam
  fn describe_rsvp_error(error: rsvp.Error(body)) -> snag.Snag {
    snag.new(case error {
  //^^^^^^^^^ Trigger "Apply to each clause individually" here
      rsvp.BadBody -> "Bad response body"
      rsvp.BadUrl(url) -> "Bad request URL: " <> url
      rsvp.HttpError(Response(status:, ..)) ->
        "Unexpected HTTP response code: " <> int.to_string(status)
      rsvp.JsonError(_) -> todo
      rsvp.NetworkError -> todo
      rsvp.UnhandledResponse(_) -> todo
    })
  }
  ```

  becomes

  ```gleam
  fn describe_rsvp_error(error: rsvp.Error(body)) -> snag.Snag {
    case error {
      rsvp.BadBody -> snag.new("Bad response body")
      rsvp.BadUrl(url) -> snag.new("Bad request URL: " <> url)
      rsvp.HttpError(Response(status:, ..)) ->
        snag.new("Unexpected HTTP response code: " <> int.to_string(status))
      rsvp.JsonError(_) -> snag.new(todo)
      rsvp.NetworkError -> snag.new(todo)
      rsvp.UnhandledResponse(_) -> snag.new(todo)
    }
  }
  ```

  ([0xda157](https://github.com/0xda157))

### Formatter

### Bug fixes
