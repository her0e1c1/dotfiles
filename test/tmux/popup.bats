#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  cat >.bash_profile <<'SH'
export PATH="$HOME/bin:${my%/*}:$PATH"
SH
}

@test "Alt-s offers main worktrees in other repositories and Alt-Shift-s switches to a linked worktree here" {
  git init -qb main one
  git init -qb main two
  git init -qb main three
  git -C two -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C two worktree add -qb feature ../review
  mkdir -p one/deep/dir
  tmux new-session -d -s one -c "$HOME/one/deep/dir" sleep 60
  tmux new-session -d -s sibling -c "$HOME/one" sleep 60
  tmux new-session -d -s scratch sleep 60
  for dir in two three review; do
    tmux new-session -d -s "$dir" -c "$HOME/$dir" sleep 60
  done
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  tmux set-environment -t one PATH /usr/bin:/bin
  cat >bin/fzf <<'SH'
#!/bin/bash
pwd -P >"$HOME/cwd"
printf '%s\n' "$@" >"$HOME/args"
tr '\000' '\n' >"$HOME/rows"
printf '\0%s\0' "$(grep -F two "$HOME/rows")"
SH
  chmod +x bin/fzf
  tmux_client tmux attach-session -t one
  wait_for_client one
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  wait_for_client two
  grep -Fx 'Session > ' args
  grep -Fx "$HOME/one/deep/dir" cwd
  grep -F three rows
  [[ $(grep -c . rows) == 2 ]]
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-S
  wait_for_client review
}

@test "Alt-s switches back despite an inherited TMUX_PANE from the first session" {
  git init -qb main one
  git init -qb main two
  TMUX_PANE=%0 tmux new-session -d -s one -c "$HOME/one" sleep 60
  tmux new-session -d -s two -c "$HOME/two" sleep 60
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  tmux_client tmux attach-session -t one
  wait_for_client one
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  wait_for_client two
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  wait_for_client one
}

@test "Alt-s keeps the error visible when all sessions belong to the same repository" {
  git init -qb main
  tmux new-session -d -s one sleep 60
  tmux new-session -d -s two sleep 60
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  tmux_client tmux attach-session -t one
  wait_for_client one
  "$REAL_TMUX" -S "$HOME/driver" send-keys M-s
  for ((i = 0; i < 100; i++)); do
    "$REAL_TMUX" -S "$HOME/driver" capture-pane -p | grep -F 'no other sessions found' && return
    sleep 0.05
  done
  "$REAL_TMUX" -S "$HOME/driver" capture-pane -p
  return 1
}
