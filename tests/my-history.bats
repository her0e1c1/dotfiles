#!/usr/bin/env bats

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/shared history"
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../home/.config/shell" && pwd)" "$HOME/.config/shell"
  cd -- "$HOME" || return
  echo "echo unwanted" >"$HISTFILE"
}

@test "my history edit refreshes the next prompt and stays out of the shared history" {
  # Tab adds a trailing space after edit. Use a real prompt between commands to run the history hook.
  # shellcheck disable=SC2016
  printf '%s\n' \
    'echo keep' \
    ' edit() { tail -n 1 "$1" >saved && mv saved "$1"; }' \
    ' EDITOR=edit' \
    'my history edit' \
    'my history edit ' \
    ' history -w "$HOME/after"' |
    bash --rcfile "$HOME/.config/shell/profile" -i 2>shell.log
  diff -u <(echo "echo keep") "$HISTFILE"
  diff -u "$HISTFILE" after
}

invoke_my() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"; fail_edit() { return 42; }; EDITOR=fail_edit; my "$@"' \
    "$HOME/.config/shell/profile" "$@"
}

@test "my rejects incomplete, unknown and extra arguments before opening the editor" {
  run -2 invoke_my
  [[ $output == "Usage: my history edit" ]]
  run -2 invoke_my history
  run -2 invoke_my other edit
  run -2 invoke_my history other
  run -2 invoke_my history edit extra
}

@test "my history edit reports a disabled history file and propagates editor failure" {
  HISTFILE='' run -1 invoke_my history edit
  [[ $output == *HISTFILE* ]]
  run -42 invoke_my history edit
  [[ -z $output ]]
}
