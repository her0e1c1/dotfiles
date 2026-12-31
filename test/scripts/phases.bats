#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home
  test "$(/bin/bash -c 'echo ~')" = "$HOME" || return
  unset XDG_STATE_HOME
  mkdir -p "$HOME/dotfiles/.git" "$HOME/Library/Application Support/Code/User"
  cp -R "$BATS_TEST_DIRNAME"/../../{scripts,home,config} "$HOME/dotfiles/"
  printf '%s\n' TARGET=macos AUTO_SYNC=1 >"$HOME/dotfiles/.env"

  export OSTYPE=darwin24
  stubs=$BATS_TEST_TMPDIR/bin
  export PATH="$stubs:$PATH"
  mkdir "$stubs"
  for command in brew claude defaults docker gh hidutil killall launchctl mise sudo; do
    stub "$command"
  done
}

stub() {
  cat >"$stubs/$1" <<'STUB'
#!/bin/bash
echo "${0##*/} $*" >>"$HOME/calls"
[[ ${FAIL-} != "${0##*/}" ]] || { echo "${0##*/} broke" >&2 && exit 7; }
STUB
  chmod +x "$stubs/$1"
}

phase() {
  "$HOME/dotfiles/scripts/$1.sh" "${@:2}"
}

@test "sync runs the steps after a failed one, then fails and names it" {
  FAIL=claude run ! phase sync
  test "${lines[${#lines[@]} - 1]}" = "❌ Error: Failed steps: claude-plugins"
  test -L "$HOME/Library/Application Support/Code/User/settings.json"
  grep -q '^defaults write' "$HOME/calls"
  grep -q '^launchctl bootstrap' "$HOME/calls"
}

@test "sync reports a step whose command fails halfway" {
  stub ln
  FAIL='ln' run ! phase sync
  test "${lines[${#lines[@]} - 1]}" = "❌ Error: Failed steps: dotfiles vscode"
  run ! grep -F "Dotfiles installation completed" <<<"$output"
}

@test "upgrade runs the steps after a failed one, then fails and names each" {
  FAIL=claude run ! phase upgrade
  test "${lines[${#lines[@]} - 1]}" = "❌ Error: Failed steps: claude-plugins"
  grep -q '^gh extension upgrade' "$HOME/calls"

  FAIL=brew run ! phase upgrade
  test "${lines[${#lines[@]} - 1]}" = "❌ Error: Failed steps: brew"
  grep -q '^claude plugin update' "$HOME/calls"
}

@test "upgrade does not ask for the sudo password" {
  run -0 phase upgrade
  grep -q '^brew upgrade --yes$' "$HOME/calls"
  run ! grep -q '^sudo' "$HOME/calls"
}

@test "sync succeeds when every step does" {
  run -0 phase sync
  test "${lines[${#lines[@]} - 1]}" = "✅ sync completed"
  grep -Fx "mise -C $HOME/dotfiles run gcp:sync" "$HOME/calls"
  grep -Fx "mise -C $HOME/dotfiles run my:install" "$HOME/calls"
}

@test "sync links .tmux.conf and leaves the user's AGENTS.md alone" {
  echo personal >"$HOME/AGENTS.md"
  run -0 phase sync --step dotfiles
  [[ $(readlink "$HOME/.tmux.conf") == "$HOME/dotfiles/home/.tmux.conf" ]]
  [[ ! -L "$HOME/AGENTS.md" && $(<"$HOME/AGENTS.md") == personal ]]
}

@test "bootstrap fails and skips the system phase when sync fails" {
  FAIL=claude run ! phase bootstrap macos
  grep -qF "✅ install completed" <<<"$output"
  run ! grep -F "Running system" <<<"$output"
}

@test "Ctrl-C stops sync" {
  cat >"$stubs/claude" <<'STUB'
#!/bin/bash
trap 'exit 1' INT
kill -INT 0
STUB
  run ! bash -c 'set -m; "$HOME/dotfiles/scripts/sync.sh" & wait $!'
  run ! grep '^defaults' "$HOME/calls"
}

@test "sync installs no skill through a ~/.claude/skills link into the checkout" {
  mkdir -p "$HOME/dotfiles/.claude/skills" "$HOME/.claude"
  ln -s "$HOME/dotfiles/.claude/skills" "$HOME/.claude/skills"
  run ! phase sync
  grep -qF "Failed steps: dotfiles mise-tools" <<<"$output"
  run ! grep 'gh skill install' "$HOME/calls"
}

@test "sync replaces the old Copilot settings link with a merged file that keeps the user's changes" {
  mkdir -p "$HOME/.copilot"
  printf '{"defaultPermissionMode":"ask"}\n' >"$BATS_TEST_TMPDIR/old.json"
  ln -s "$BATS_TEST_TMPDIR/old.json" "$HOME/.copilot/settings.json"
  run ! phase doctor macos
  grep -qxF "❌ Not merged: config/copilot/settings.json into ~/.copilot/settings.json" <<<"$output"

  run -0 phase sync --step dotfiles
  test ! -L "$HOME/.copilot/settings.json"
  jq -e '.defaultPermissionMode == "assisted"' "$HOME/.copilot/settings.json"

  jq '.theme = "github"' "$HOME/.copilot/settings.json" >"$BATS_TEST_TMPDIR/new.json"
  mv "$BATS_TEST_TMPDIR/new.json" "$HOME/.copilot/settings.json"
  run -0 phase sync --step dotfiles
  jq -e '.theme == "github" and .defaultPermissionMode == "assisted"' "$HOME/.copilot/settings.json"
  run phase doctor macos
  run ! grep -F "Not merged" <<<"$output"
}
