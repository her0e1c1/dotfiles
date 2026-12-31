#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home
  test "$(/bin/bash -c 'echo ~')" = "$HOME" || return
  mkdir -p "$HOME/dotfiles"
  cp -R "$BATS_TEST_DIRNAME"/../../{scripts,home,config} "$HOME/dotfiles/"
  printf '%s\n' TARGET=macos APT_PACKAGES=apt-a,apt-b BREW_PACKAGES=brew-a,user/tap/brew-b \
    CASK_PACKAGES=cask-a,cask-b >"$HOME/dotfiles/.env"

  stubs=$BATS_TEST_TMPDIR/bin
  export PATH="$stubs:$PATH"
  mkdir "$stubs"
  for command in apt-cache brew docker launchctl mise sudo; do
    cat >"$stubs/$command" <<'STUB'
#!/bin/bash
echo "${0##*/} $*" >>"$HOME/calls"
STUB
    chmod +x "$stubs/$command"
  done
}

installer() {
  /bin/bash -euo pipefail -c 'source ~/dotfiles/scripts/lib/steps.sh; "$@"' _ "$@"
}

@test "the apt step installs APT_PACKAGES only" {
  installer install_apt_packages
  grep -qE '^sudo apt-get install -y --no-upgrade .*\bjq\b.* apt-a apt-b$' "$HOME/calls"
  run ! grep -E 'brew-|cask-' "$HOME/calls"
}

@test "the brew step installs BREW_PACKAGES only" {
  installer install_brew_packages
  grep -qE '^brew install --formula .*\bjq\b.* brew-a user/tap/brew-b$' "$HOME/calls"
  run ! grep -E 'apt-|cask-' "$HOME/calls"
}

@test "the cask step installs CASK_PACKAGES only" {
  installer install_brew_casks
  grep -qE '^brew install --cask --adopt .*\bcodex\b.* cask-a cask-b$' "$HOME/calls"
  run ! grep -E 'apt-|brew-' "$HOME/calls"
}

@test "a package list allows spaces, stray commas and CRLF" {
  printf 'APT_PACKAGES=, apt-a, apt-b ,\r\n' >"$HOME/dotfiles/.env"
  test "$(installer extra_packages APT_PACKAGES)" = $'apt-a\napt-b'
}

@test "an empty or missing package list adds nothing" {
  echo 'APT_PACKAGES=' >"$HOME/dotfiles/.env"
  run -0 installer extra_packages APT_PACKAGES
  test -z "$output"
  run -0 installer extra_packages BREW_PACKAGES
  test -z "$output"
}

@test "doctor reports missing formulae and casks, and not installed ones" {
  cat >"$stubs/brew" <<'STUB'
#!/bin/bash
[[ $2 == --cask ]] && echo cask-b || echo brew-b
STUB
  OSTYPE=darwin24 run ! "$HOME/dotfiles/scripts/doctor.sh"
  grep -qF "Missing brew package: brew-a" <<<"$output"
  grep -qF "Missing cask package: cask-a" <<<"$output"
  run ! grep -E 'package: .*(brew-b|cask-b|apt-)' <<<"$output"
}

@test "sync installs scoped npm packages together and allows only Claude Code's install script" {
  echo 'NPM_PACKAGES=@anthropic-ai/claude-code, @openai/codex' >>"$HOME/dotfiles/.env"
  OSTYPE=darwin24 "$HOME/dotfiles/scripts/sync.sh" macos --step npm
  test -d "$HOME/.local/lib"
  grep -Fx "mise -C $HOME exec -- npm install -g --prefix $HOME/.local --min-release-age=7 --ignore-scripts=false --strict-allow-scripts --allow-scripts=@anthropic-ai/claude-code -- @anthropic-ai/claude-code @openai/codex" "$HOME/calls"
}

@test "doctor and sync skip installed npm packages and keep install scripts off for other tools" {
  echo 'NPM_PACKAGES=@anthropic-ai/claude-code,@openai/codex' >>"$HOME/dotfiles/.env"
  modules=$HOME/.local/lib/node_modules
  mkdir -p "$modules/@anthropic-ai/claude-code"
  touch "$modules/@anthropic-ai/claude-code/package.json"
  OSTYPE=darwin24 run ! "$HOME/dotfiles/scripts/doctor.sh"
  grep -qF 'Missing npm package: @openai/codex' <<<"$output"
  run ! grep -F 'Missing npm package: @anthropic-ai/claude-code' <<<"$output"
  installer install_npm_packages
  grep -qF -- '--ignore-scripts -- @openai/codex' "$HOME/calls"
  mkdir -p "$modules/@openai/codex"
  touch "$modules/@openai/codex/package.json"
  : >"$HOME/calls"
  installer install_npm_packages
  test ! -s "$HOME/calls"
}

@test "npm is opt-in and rejects options in the package list" {
  installer install_npm_packages
  echo 'NPM_PACKAGES=@openai/codex,--force' >>"$HOME/dotfiles/.env"
  run ! installer install_npm_packages
  test ! -s "$HOME/calls"
}

@test "upgrade updates only installed npm packages with the same options as sync" {
  echo 'NPM_PACKAGES=@anthropic-ai/claude-code,@openai/codex' >>"$HOME/dotfiles/.env"
  mkdir -p "$HOME/.local/lib/node_modules/@anthropic-ai/claude-code"
  touch "$HOME/.local/lib/node_modules/@anthropic-ai/claude-code/package.json"
  OSTYPE=darwin24 "$HOME/dotfiles/scripts/upgrade.sh" macos --step npm
  test "$(cat "$HOME/calls")" = "mise -C $HOME exec -- npm install -g --prefix $HOME/.local --min-release-age=7 --ignore-scripts=false --strict-allow-scripts --allow-scripts=@anthropic-ai/claude-code -- @anthropic-ai/claude-code"
}

@test "upgrade does nothing when NPM_PACKAGES is empty" {
  OSTYPE=darwin24 "$HOME/dotfiles/scripts/upgrade.sh" macos --step npm
  test ! -s "$HOME/calls"
}
