#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  mkdir "$BATS_TEST_TMPDIR/bin"
  printf '#!/bin/sh\nprintf "%%s\\n" "$@" >"%s"\n' "$BATS_TEST_TMPDIR/opened" >"$BATS_TEST_TMPDIR/bin/vi"
  chmod +x "$BATS_TEST_TMPDIR/bin/vi"
  export GCP_TARGET=foo-dev PATH="$BATS_TEST_TMPDIR/bin:$PATH"
  unset VISUAL EDITOR
}

opened() {
  diff -u - "$BATS_TEST_TMPDIR/opened"
}

@test "target edit opens the file of the selected target" {
  run -0 ./cli.sh target edit
  opened <<<"$HOME/.config/gcp/foo-dev.env"
}

@test "target edit opens the named target instead of the selected one" {
  run -0 ./cli.sh target edit foo-prod
  opened <<<"$HOME/.config/gcp/foo-prod.env"
}

@test "target edit opens vi whatever VISUAL and EDITOR say" {
  VISUAL=false EDITOR=false run -0 ./cli.sh target edit
  opened <<<"$HOME/.config/gcp/foo-dev.env"
}

@test "target edit stops without a name or a selected target" {
  unset GCP_TARGET
  run -2 --separate-stderr ./cli.sh target edit
  grep -F 'No target is selected' <<<"$stderr"
  test ! -e "$BATS_TEST_TMPDIR/opened"
}

@test "target edit stops when the target has no file and says how to create it" {
  run -1 --separate-stderr ./cli.sh target edit foo-qa
  grep -F 'gcp target add foo-qa' <<<"$stderr"
  test ! -e "$BATS_TEST_TMPDIR/opened"
  test ! -e "$HOME/.config/gcp/foo-qa.env"
}

@test "target edit rejects an unsafe name" {
  run -2 --separate-stderr ./cli.sh target edit ../escaped
  grep -F 'A target needs a name like dev' <<<"$stderr"
  test ! -e "$BATS_TEST_TMPDIR/opened"
}
