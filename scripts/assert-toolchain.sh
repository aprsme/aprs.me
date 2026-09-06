#!/usr/bin/env sh
# Assert the runtime Erlang/OTP and Elixir versions match the versions the
# workflow claims to be testing against.
#
# The Forgejo jobs run inside a mutable `elixir-base:latest` container, so
# nothing else in CI guarantees which toolchain actually executes the gate.
# Without this check a nightly base-image rebuild silently shifts the runtime
# while the workflow env (and the PR description) still advertise the old pair.
set -eu

: "${OTP_VERSION:?OTP_VERSION must be set}"
: "${ELIXIR_VERSION:?ELIXIR_VERSION must be set}"

# System.otp_release/0 and erlang:system_info(otp_release) only report the
# major ("29"); the full patch version lives in releases/<major>/OTP_VERSION.
actual_otp="$(erl -noshell -eval '{ok,V}=file:read_file(filename:join([code:root_dir(),"releases",erlang:system_info(otp_release),"OTP_VERSION"])),io:fwrite("~s",[string:trim(V)]),halt().')"
actual_elixir="$(elixir -e 'IO.write(System.version())')"

if [ "$actual_otp" != "$OTP_VERSION" ] || [ "$actual_elixir" != "$ELIXIR_VERSION" ]; then
  echo "toolchain mismatch: runtime has OTP ${actual_otp} / Elixir ${actual_elixir}," \
    "workflow pins OTP ${OTP_VERSION} / Elixir ${ELIXIR_VERSION}" >&2
  echo "update the job env in .forgejo/workflows/ci.yml (and .github/workflows/ci.yml)" \
    "or pin the container image to a tag carrying the expected pair" >&2
  exit 1
fi

echo "toolchain OK: OTP ${actual_otp} / Elixir ${actual_elixir}"
