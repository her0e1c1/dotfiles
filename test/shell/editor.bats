#!/usr/bin/env bats

# Test that the profile opens files in the host's vi. The Neovim container sees only the current
# directory, so it cannot open a recent file or a temporary file that lies elsewhere.

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" OPENED="$BATS_TEST_TMPDIR/opened"
  mkdir -p "$HOME/work" "$HOME/other" "$BATS_TEST_TMPDIR/bin"
  touch "$HOME/other/file"
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s\\n" "$@" >"$OPENED"\n' >"$BATS_TEST_TMPDIR/bin/vi"
  # The launcher finds the image, so it does not fall back to vi.
  printf '#!/bin/sh\n' >"$BATS_TEST_TMPDIR/bin/docker"
  chmod +x "$BATS_TEST_TMPDIR/bin/vi" "$BATS_TEST_TMPDIR/bin/docker"
  cd "$HOME/work" || return
}

# /bin/bash is Bash 3.2 on macOS.
in_profile() {
  EDITOR=nvim /bin/bash -c '
    . "$0/home/.config/shell/profile" >/dev/null
    PATH="$1:$0/home/.local/bin:$PATH"
    shift
    "$@"
  ' "$BATS_TEST_DIRNAME/../.." "$BATS_TEST_TMPDIR/bin" "$@"
}

@test "open_file opens a file outside the current directory in vi" {
  in_profile open_file "$HOME/other/file" 3
  diff -u <(printf '%s\n' "$HOME/other/file" +3) "$OPENED"
}

@test "a program that runs EDITOR opens a file outside the current directory in vi" {
  # shellcheck disable=SC2016
  in_profile sh -c '$EDITOR "$1"' _ "$HOME/other/file"
  diff -u <(printf '%s\n' "$HOME/other/file") "$OPENED"
}

@test "v opens a file read-only in the host's vi" {
  mkdir -p "$HOME/.config"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell" "$HOME/.config/shell"
  mv "$HOME/other/file" "$HOME/other/my file"
  # shellcheck disable=SC2016
  PATH="$BATS_TEST_TMPDIR/bin:$PATH" HISTFILE=/dev/null \
    /bin/bash --rcfile "$HOME/.config/shell/profile" -ic 'v "$HOME/other/my file"'
  diff -u <(printf '%s\n' -R "$HOME/other/my file") "$OPENED"
}
