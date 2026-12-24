#!/usr/bin/env bats
# mise runs on the host. The container runs every file without this tag.
# bats file_tags=host

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  mkdir "$BATS_TEST_TMPDIR/checkout"
  cp mise.toml .env.example target.sh "$BATS_TEST_TMPDIR/checkout/"
  cd -- "$BATS_TEST_TMPDIR/checkout" || return
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/.config/gcp"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  # The stub editor records its arguments, one per line.
  mkdir "$BATS_TEST_TMPDIR/bin"
  editor="$BATS_TEST_TMPDIR/bin/editor"
  printf '#!/bin/sh\nprintf "%%s\\n" "$@" >"%s"\n' "$BATS_TEST_TMPDIR/opened" >"$editor"
  chmod +x "$editor"
  export GCP_TARGET=foo-dev EDITOR="$editor"
  unset VISUAL
}

opened() {
  diff -u - "$BATS_TEST_TMPDIR/opened"
}

@test "edit-target opens the file of the selected target" {
  run -0 mise run edit-target
  opened <<<"$HOME/.config/gcp/foo-dev.env"
}

@test "edit-target opens the named target instead of the selected one" {
  run -0 mise run edit-target foo-prod
  opened <<<"$HOME/.config/gcp/foo-prod.env"
}

@test "edit-target prefers VISUAL and passes the options in it" {
  VISUAL="$editor --wait" EDITOR=false run -0 mise run edit-target
  printf '%s\n' --wait "$HOME/.config/gcp/foo-dev.env" | opened
}

@test "edit-target uses vi when neither VISUAL nor EDITOR is set" {
  cp "$editor" "$BATS_TEST_TMPDIR/bin/vi"
  unset EDITOR
  PATH="$BATS_TEST_TMPDIR/bin:$PATH" run -0 mise run edit-target
  opened <<<"$HOME/.config/gcp/foo-dev.env"
}

@test "edit-target stops without a name or a selected target" {
  unset GCP_TARGET
  run -2 --separate-stderr mise run edit-target
  grep -F 'No target is selected' <<<"$stderr"
  test ! -e "$BATS_TEST_TMPDIR/opened"
}

@test "edit-target stops when the target has no file and says how to create it" {
  run -1 --separate-stderr mise run edit-target foo-qa
  grep -F 'gcp add-target foo-qa --project' <<<"$stderr"
  test ! -e "$BATS_TEST_TMPDIR/opened"
  test ! -e "$HOME/.config/gcp/foo-qa.env"
}

@test "edit-target rejects an unsafe name" {
  run -2 --separate-stderr mise run edit-target ../escaped
  grep -F 'A target needs a name like foo-dev' <<<"$stderr"
  test ! -e "$BATS_TEST_TMPDIR/opened"
}
