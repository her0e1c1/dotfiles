#!/usr/bin/env bats

# Test that PACKAGES in .env adds packages to the brew and apt steps and to doctor.sh. Stubs stand in
# for the package managers.

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home
  # The scripts read ~/dotfiles/.env, so stop unless a new Bash expands ~ to the temporary home.
  test "$(/bin/bash -c 'echo ~')" = "$HOME" || return
  mkdir -p "$HOME/dotfiles"
  cp -R "$BATS_TEST_DIRNAME"/../{scripts,home,config} "$HOME/dotfiles/"

  stubs=$BATS_TEST_TMPDIR/bin
  export PATH="$stubs:$PATH"
  mkdir "$stubs"
  for command in apt-cache brew docker launchctl mise sudo; do
    # shellcheck disable=SC2016
    printf '#!/bin/bash\necho "${0##*/} $*" >>"$HOME/calls"\n' >"$stubs/$command"
    chmod +x "$stubs/$command"
  done
}

# Run a function of the installer in the Bash that macOS ships.
# Usage: installer FUNCTION
installer() {
  /bin/bash -euo pipefail -c 'source ~/dotfiles/scripts/lib/steps.sh; "$1"' _ "$1"
}

@test "the brew step installs the packages in PACKAGES" {
  echo 'PACKAGES=ffmpeg,user/tap/tool' >"$HOME/dotfiles/.env"
  installer install_brew_packages
  grep -qE '^brew install --formula .*\bjq\b.* ffmpeg user/tap/tool$' "$HOME/calls"
}

@test "the apt step installs the packages in PACKAGES" {
  echo 'PACKAGES=ffmpeg,ripgrep' >"$HOME/dotfiles/.env"
  installer install_apt_packages
  grep -qE '^sudo apt-get install -y --no-upgrade .*\bjq\b.* ffmpeg ripgrep$' "$HOME/calls"
}

@test "PACKAGES allows spaces, stray commas and CRLF" {
  printf 'PACKAGES=, ffmpeg, ripgrep ,\r\n' >"$HOME/dotfiles/.env"
  test "$(installer extra_packages)" = $'ffmpeg\nripgrep'
}

@test "an empty or missing PACKAGES adds nothing" {
  run -0 installer extra_packages
  test -z "$output"
  echo 'PACKAGES=' >"$HOME/dotfiles/.env"
  run -0 installer extra_packages
  test -z "$output"
}

@test "doctor reports a missing package in PACKAGES, and not an installed one" {
  printf '%s\n' TARGET=macos PACKAGES=ffmpeg,user/tap/tool >"$HOME/dotfiles/.env"
  printf '#!/bin/bash\necho tool\n' >"$stubs/brew"
  # Bash keeps an OSTYPE from the environment, so the macos target also runs on Linux.
  OSTYPE=darwin24 run ! "$HOME/dotfiles/scripts/doctor.sh"
  grep -qF "Missing brew package: ffmpeg" <<<"$output"
  run ! grep -F "user/tap/tool" <<<"$output"
}
