#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  export PATH="${my%/*}:$PATH"
}

@test "Alt-s opens the session picker in the active pane's directory and switches the attached client" {
  mkdir -p one/deep/dir
  tmux new-session -d -s one -c "$HOME/one/deep/dir" sleep 60
  tmux new-session -d -s two sleep 60
  tmux new-session -d -s three sleep 60
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  cat >bin/fzf <<'SH'
#!/bin/bash
pwd -P >"$HOME/cwd"
printf '%s\n' "$@" >"$HOME/args"
tr '\000' '\n' >"$HOME/rows"
printf '\0%s\0' "$(grep -F two "$HOME/rows")"
SH
  tmux_client tmux attach-session -t one
  wait_for_client one
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  wait_for_client two
  grep -Fx 'Session > ' args
  grep -Fx "$HOME/one/deep/dir" cwd
  grep -F three rows
  run ! grep -F one rows
}
