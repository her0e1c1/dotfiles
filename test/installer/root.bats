#!/usr/bin/env bats

# Runs as root in the container that run.sh starts, before sudo is installed.

bats_require_minimum_version 1.5.0

# Root would set up its own account, so every entry point must stop before it writes a file (#26).
@test "every entry point refuses root and writes nothing" {
  home=$BATS_TEST_TMPDIR/home
  mkdir "$home"
  for script in bootstrap install sync system upgrade doctor; do
    echo "$script.sh"
    HOME=$home run ! bash "/src/scripts/$script.sh" wsl
    grep -q "not as root" <<<"$output"
  done
  test -z "$(ls -A "$home")"
}
