#!/usr/bin/env bats

# Test how sync.sh, upgrade.sh and bootstrap.sh handle a failed step (#745). They run for the macos
# target in a temporary home. Stubs stand in for the commands that would change the machine.

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home
  # The scripts write through ~, so stop unless a new Bash expands it to the temporary home.
  test "$(/bin/bash -c 'echo ~')" = "$HOME" || return
  unset XDG_STATE_HOME
  mkdir -p "$HOME/dotfiles/.git" "$HOME/Library/Application Support/Code/User"
  cp -R "$BATS_TEST_DIRNAME"/../../{scripts,home,config} "$HOME/dotfiles/"
  printf '%s\n' TARGET=macos AUTO_SYNC=1 >"$HOME/dotfiles/.env"

  # Bash keeps an OSTYPE from the environment, so the macos target also runs on Linux.
  export OSTYPE=darwin24
  stubs=$BATS_TEST_TMPDIR/bin
  export PATH="$stubs:$PATH"
  mkdir "$stubs"
  for command in brew claude defaults docker gh hidutil killall launchctl mise sudo; do
    stub "$command"
  done
}

# Make COMMAND log its arguments, and fail with the text "COMMAND broke" when $FAIL names it.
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
  # The vscode, macos and auto-sync steps.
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

# Homebrew resets the sudo timestamp before its own sudo, so a password asked up front is never used (#733).
@test "upgrade does not ask for the sudo password" {
  run -0 phase upgrade
  grep -q '^brew upgrade --yes$' "$HOME/calls"
  run ! grep -q '^sudo' "$HOME/calls"
}

@test "sync succeeds when every step does" {
  run -0 phase sync
  test "${lines[${#lines[@]} - 1]}" = "✅ sync completed"
  grep -Fx "mise -C $HOME/dotfiles run my:build" "$HOME/calls"
}

@test "bootstrap fails and skips the system phase when sync fails" {
  FAIL=claude run ! phase bootstrap macos
  grep -qF "✅ install completed" <<<"$output"
  run ! grep -F "Running system" <<<"$output"
}

# mise and brew catch Ctrl-C and exit by themselves, which must not look like one more failed step.
@test "Ctrl-C stops sync" {
  cat >"$stubs/claude" <<'STUB'
#!/bin/bash
trap 'exit 1' INT
kill -INT 0
STUB
  # Job control gives sync a process group of its own, as a terminal does.
  run ! bash -c 'set -m; "$HOME/dotfiles/scripts/sync.sh" & wait $!'
  run ! grep '^defaults' "$HOME/calls"
}

# The dotfiles step stops at such a link. The next step must not write through it into the checkout.
@test "sync installs no skill through a ~/.claude/skills link into the checkout" {
  mkdir -p "$HOME/dotfiles/.claude/skills" "$HOME/.claude"
  ln -s "$HOME/dotfiles/.claude/skills" "$HOME/.claude/skills"
  run ! phase sync
  grep -qF "Failed steps: dotfiles mise-tools" <<<"$output"
  run ! grep 'gh skill install' "$HOME/calls"
}
