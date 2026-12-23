#!/usr/bin/env bats

# Test gcloud_login and gcloud_login_adc with a stub gcloud, so no test signs in.

# For run -<status>.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" CALLS="$BATS_TEST_TMPDIR/calls"
  mkdir "$HOME"
}

# Runs a profile function with a gcloud that records one argument per line and exits with $1.
# /bin/bash is Bash 3.2 on macOS. A function wins over the gcloud that the profile puts on PATH.
login() {
  # shellcheck disable=SC2016
  GCLOUD_STATUS=$1 /bin/bash -c '
    gcloud() {
      printf "%s\n" "$@" >"$CALLS"
      return "$GCLOUD_STATUS"
    }
    . "$0" >/dev/null
    "$@"
  ' "$BATS_TEST_DIRNAME/../home/.config/shell/profile" "${@:2}"
}

@test "gcloud_login signs in without a browser and passes its arguments on" {
  login 0 gcloud_login "my account" --force
  diff -u <(printf '%s\n' auth login --no-launch-browser "my account" --force) "$CALLS"
}

@test "gcloud_login_adc sets application default credentials and passes its arguments on" {
  login 0 gcloud_login_adc --scopes "a b"
  diff -u <(printf '%s\n' auth application-default login --no-launch-browser --scopes "a b") "$CALLS"
}

@test "both functions return the status of a failed sign-in" {
  run -3 login 3 gcloud_login
  run -3 login 3 gcloud_login_adc
}
