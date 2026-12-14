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
chmod +x "$RELOCATED_DIR/entrypoint_0.1.0.sh"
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

echo "Checking that the shipped entrypoint_0.1.0.sh itself boots the relocated release"
"$RELOCATED_DIR/entrypoint_0.1.0.sh" run >entrypoint_output.txt 2>&1 &
ENTRYPOINT_PID=$!
sleep 1
if ! kill -0 "$ENTRYPOINT_PID" 2>/dev/null; then
  echo "ERROR: entrypoint_0.1.0.sh run exited unexpectedly"
  cat entrypoint_output.txt
  exit 1
fi
kill "$ENTRYPOINT_PID" 2>/dev/null || true
wait "$ENTRYPOINT_PID" 2>/dev/null || true
echo "entrypoint_0.1.0.sh booted the relocated release successfully"
rm -f entrypoint_output.txt

echo "Checking that exporting a second version into the same directory keeps"
echo "the first version's entry point script intact, rather than overwriting"
echo "it the way a fixed, unversioned entrypoint.sh name would"
sed -i.bak 's/version = "0.1.0"/version = "0.2.0"/' gleam.toml
rm -fr build
g export otp-release
cp -r build/otp-release/. "$RELOCATED_DIR/"
mv gleam.toml.bak gleam.toml
rm -fr build

if [ ! -f "$RELOCATED_DIR/entrypoint_0.1.0.sh" ]; then
  echo "ERROR: entrypoint_0.1.0.sh should still exist after copying 0.2.0's release in"
  exit 1
fi
if [ ! -f "$RELOCATED_DIR/entrypoint_0.2.0.sh" ]; then
  echo "ERROR: entrypoint_0.2.0.sh should have been added alongside entrypoint_0.1.0.sh"
  exit 1
fi
echo "both entrypoint_0.1.0.sh and entrypoint_0.2.0.sh are present"

echo "Checking that entrypoint_0.1.0.sh still boots its own release after 0.2.0 was copied in"
"$RELOCATED_DIR/entrypoint_0.1.0.sh" run >entrypoint_output.txt 2>&1 &
ENTRYPOINT_PID=$!
sleep 1
if ! kill -0 "$ENTRYPOINT_PID" 2>/dev/null; then
  echo "ERROR: entrypoint_0.1.0.sh run exited unexpectedly after 0.2.0 was copied in"
  cat entrypoint_output.txt
  exit 1
fi
kill "$ENTRYPOINT_PID" 2>/dev/null || true
wait "$ENTRYPOINT_PID" 2>/dev/null || true
echo "entrypoint_0.1.0.sh still boots its own release correctly"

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
