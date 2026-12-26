#!/usr/bin/env bats

# Test which target the setup scripts save in .env (#763). sync.sh runs one step in a temporary home.

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home
  # The scripts write through ~, so stop unless a new Bash expands it to the temporary home.
  test "$(/bin/bash -c 'echo ~')" = "$HOME" || return
  unset XDG_STATE_HOME
  mkdir -p "$HOME/dotfiles"
  cp -R "$BATS_TEST_DIRNAME"/../../{scripts,home,config} "$HOME/dotfiles/"
  env_file=$HOME/dotfiles/.env
  # Bash keeps an OSTYPE from the environment, so the macos targets also run on Linux.
  export OSTYPE=darwin24
}

sync_dotfiles() {
  "$HOME/dotfiles/scripts/sync.sh" "$@" --step dotfiles
}

# Usage: expect_env FORMAT
# shellcheck disable=SC2059 # The format holds the line endings.
expect_env() {
  diff <(printf "$1") "$env_file"
}

@test "a target that differs from the saved one replaces it, and the next run uses it" {
  echo TARGET=macos >"$env_file"
  run -0 sync_dotfiles macos-server
  grep -qF "Saved TARGET=macos-server" <<<"$output"
  run -0 sync_dotfiles
  grep -qF "Running sync for macos-server" <<<"$output"
}

@test "saving a target keeps every other line, the line endings and the file mode" {
  printf '# TARGET=wsl\r\nTARGET=macos\r\n\r\nLOCAL_HOSTNAME=\r\n# end' >"$env_file"
  chmod 600 "$env_file"
  sync_dotfiles macos-server
  expect_env '# TARGET=wsl\r\nTARGET=macos-server\r\n\r\nLOCAL_HOSTNAME=\r\n# end'
  test "$(find "$env_file" -perm 600)" = "$env_file"
}

# The last TARGET line is the one that the scripts read.
@test "saving a target changes the last TARGET line" {
  printf 'TARGET=macos-server\nTARGET=macos\n' >"$env_file"
  sync_dotfiles macos-server
  expect_env 'TARGET=macos-server\nTARGET=macos-server\n'
}

@test "saving a target adds a line to a .env that has none" {
  printf '# TARGET=macos' >"$env_file"
  sync_dotfiles macos
  expect_env '# TARGET=macos\nTARGET=macos\n'
}

@test "the saved target leaves .env alone, given or not" {
  printf 'TARGET=macos\r\n# end' >"$env_file"
  for target in '' macos; do
    run -0 sync_dotfiles ${target:+"$target"}
    run ! grep -F "Saved" <<<"$output"
    expect_env 'TARGET=macos\r\n# end'
  done
}

@test "saving a target writes through a linked .env" {
  echo TARGET=macos >"$HOME/env"
  ln -s ../env "$env_file"
  sync_dotfiles macos-server
  test -L "$env_file"
  expect_env 'TARGET=macos-server\n'
}

@test "a .env that cannot be written stops the run and keeps its contents" {
  echo TARGET=macos >"$env_file"
  chmod 400 "$env_file"
  run ! sync_dotfiles macos-server
  expect_env 'TARGET=macos\n'
}
