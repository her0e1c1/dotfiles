#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  cat >.bash_profile <<'SH'
export PATH="$HOME/bin:${my%/*}:$PATH"
SH
}

@test "Alt-s loads the login PATH and switches to a linked worktree from the active pane's directory" {
  git init -qb main one
  git -C one -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C one worktree add -qb two ../two
  mkdir -p one/deep/dir
  tmux new-session -d -s one -c "$HOME/one/deep/dir" sleep 60
  tmux new-session -d -s two -c "$HOME/two" sleep 60
  tmux new-session -d -s three sleep 60
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  tmux set-environment -t one PATH /usr/bin:/bin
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

@test "Alt-s switches back despite an inherited TMUX_PANE from the first session" {
  TMUX_PANE=%0 tmux new-session -d -s one sleep 60
  tmux new-session -d -s two sleep 60
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  tmux_client tmux attach-session -t one
  wait_for_client one
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  wait_for_client two
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  wait_for_client one
}

@test "Alt-s displays a message when there is only one session" {
  tmux new-session -d -s one sleep 60
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  tmux_client tmux attach-session -t one
  wait_for_client one
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  for ((i = 0; i < 100; i++)); do
    "$REAL_TMUX" -S "$HOME/driver" capture-pane -p | grep -F 'No other tmux sessions' && return
    sleep 0.05
  done
  "$REAL_TMUX" -S "$HOME/driver" capture-pane -p
  return 1
}
