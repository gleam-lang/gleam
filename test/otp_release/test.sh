#!/bin/sh

# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors

set -eu

GLEAM_COMMAND=${GLEAM_COMMAND:-"cargo run --quiet --"}

g() {
  echo "Running: $GLEAM_COMMAND $@"
  $GLEAM_COMMAND "$@"
}

echo Resetting the build directory to get to a known state
rm -fr build
rm -f erl_crash.dump status.txt

echo Building the OTP release
g export otp-release

RELEASE_DIR=build/otp-release
RELEASE="$RELEASE_DIR/releases/0.1.0/otp_release_test"

echo "Checking that the .rel file lists every application, including ssl's own"
echo "transitive dependencies (crypto, public_key, asn1), which are only"
echo "reachable through extra_applications rather than a direct dependency"
for app in otp_release_test gleam_stdlib kernel stdlib ssl crypto public_key asn1; do
  if ! grep -q "{$app," "$RELEASE.rel"; then
    echo "ERROR: $app should be in the .rel file but was not found"
    cat "$RELEASE.rel"
    exit 1
  fi
done
echo "every expected application found in the .rel file"

echo "Copying the release to a different absolute path, the way it would be"
echo "copied to a deployment server, to check it does not secretly depend on"
echo "the directory it happened to be built in"
RELOCATED_PARENT=$(mktemp -d)
RELOCATED_DIR="$RELOCATED_PARENT/otp-release"
cp -r "$RELEASE_DIR" "$RELOCATED_DIR"
chmod +x "$RELOCATED_DIR/entrypoint.sh"
RELOCATED_RELEASE="$RELOCATED_DIR/releases/0.1.0/otp_release_test"

echo "Booting the relocated release and checking init:get_status() reaches"
echo "{started, started} (unlike erlang-shipment, which boots via a blocking"
echo "-eval call to main and so never leaves {starting, started})"
erl -boot "$RELOCATED_RELEASE" -boot_var RELEASE_ROOT "$RELOCATED_DIR" -noshell -eval '
spawn(fun() ->
    timer:sleep(1000),
    Status = init:get_status(),
    SslRunning = lists:keymember(ssl, 1, application:which_applications()),
    {ok, Fd} = file:open("status.txt", [write]),
    io:format(Fd, "~p~n~p~n", [Status, SslRunning]),
    file:close(Fd),
    halt()
end).
'

STATUS=$(sed -n 1p status.txt)
SSL_RUNNING=$(sed -n 2p status.txt)

if [ "$STATUS" != "{started,started}" ]; then
  echo "ERROR: expected init:get_status() to be {started,started} but got $STATUS"
  exit 1
fi
echo "init:get_status() -> $STATUS"

if [ "$SSL_RUNNING" != "true" ]; then
  echo "ERROR: expected ssl (from extra_applications) to be running but got $SSL_RUNNING"
  exit 1
fi
echo "ssl application (from extra_applications) is running"

echo "Checking that the shipped entrypoint.sh itself boots the relocated release"
"$RELOCATED_DIR/entrypoint.sh" run >entrypoint_output.txt 2>&1 &
ENTRYPOINT_PID=$!
sleep 1
if ! kill -0 "$ENTRYPOINT_PID" 2>/dev/null; then
  echo "ERROR: entrypoint.sh run exited unexpectedly"
  cat entrypoint_output.txt
  exit 1
fi
kill "$ENTRYPOINT_PID" 2>/dev/null || true
wait "$ENTRYPOINT_PID" 2>/dev/null || true
echo "entrypoint.sh booted the relocated release successfully"

rm -rf "$RELOCATED_PARENT" entrypoint_output.txt

echo Checking that a project with no application_start_module configured is rejected
cp gleam.toml gleam.toml.orig
grep -v 'application_start_module' gleam.toml.orig > gleam.toml
rm -fr build
if g export otp-release > missing_start_module_output.txt 2>&1; then
  mv gleam.toml.orig gleam.toml
  echo "ERROR: export otp-release should fail without application_start_module configured"
  cat missing_start_module_output.txt
  exit 1
fi
if ! grep -q "application_start_module" missing_start_module_output.txt; then
  mv gleam.toml.orig gleam.toml
  echo "ERROR: the error message should mention application_start_module"
  cat missing_start_module_output.txt
  exit 1
fi
mv gleam.toml.orig gleam.toml
echo "correctly rejected with no application_start_module configured"

rm -f status.txt erl_crash.dump missing_start_module_output.txt
rm -fr build

echo
echo Success!
echo
