#!/usr/bin/env bats
# The launcher runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Docker reads all of standard input while the command runs. A command must still get all of it, and
# input that the command leaves must not vanish without a sign.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  # Docker finds its endpoint through its own config. Without ~/dotfiles, run.sh must use its own checkout.
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR"
  cd -- "$HOME" || return
  unset GCP_TARGET CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  launcher=$BATS_TEST_DIRNAME/../../gcp/run.sh
}

@test "a command that reads standard input gets all of it, without a warning" {
  run -0 --separate-stderr bash -c '"$0" cat <<<"$1"' "$launcher" $'one\ntwo'
  diff -u <(printf '%s\n' one two) <(echo "$output")
  run ! grep -F 'standard input' <<<"$stderr"
}

@test "a command given /dev/null gives no warning" {
  run -0 --separate-stderr "$launcher" true </dev/null
  run ! grep -F 'standard input' <<<"$stderr"
}

@test "a while read loop warns that its remaining lines are lost and keeps the exit code" {
  run -0 --separate-stderr bash -c '
    printf "%s\n" a b c | while read -r line; do "$0" sh -c "exit 3"; echo "$line $?"; done' "$launcher"
  diff -u <(echo 'a 3') <(echo "$output")
  grep -Fx 'run.sh: sh did not read all of standard input, and the rest is lost. In a while read loop, add </dev/null to it.' <<<"$stderr"
}
