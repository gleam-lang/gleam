#!/bin/sh

set -eu

PACKAGE=$PACKAGE_NAME_FROM_GLEAM
RELEASE_VERSION=$RELEASE_VERSION_FROM_GLEAM
# RELEASE_ROOT (passed to -boot_var below) has to be absolute: the boot
# script substitutes it directly into each application's code path, which
# the code loader then resolves without regard to the current directory.
BASE=$(cd "$(dirname "$0")" && pwd)
COMMAND="${1-default}"

# Unlike the erlang-shipment entrypoint this boots the release through its
# boot script, so the code path for every application is already set up by
# the boot instructions and `init` reports `started` once boot completes,
# rather than staying at `starting` forever waiting for a `main` call to
# return.
run() {
  exec erl \
    -boot "$BASE/releases/$RELEASE_VERSION/$PACKAGE" \
    -boot_var RELEASE_ROOT "$BASE" \
    -noshell \
    -extra "$@"
}

shell() {
  erl -pa "$BASE"/*/ebin
}

case "$COMMAND" in
run)
  shift
  run "$@"
  ;;

shell)
  shell
  ;;

*)
  echo "usage:" >&2
  echo "  entrypoint.sh \$COMMAND" >&2
  echo "" >&2
  echo "commands:" >&2
  echo "  run    Boot the release" >&2
  echo "  shell  Run an Erlang shell with the release code on the path" >&2
  exit 1
  ;;
esac
