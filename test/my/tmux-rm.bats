#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
}

@test "my t rm skips the picker when all sessions are attached" {
  tmux new-session -d -s live sleep 60
  tmux_client tmux attach-session -t live
  wait_for_client live
  run -0 "$my" t rm
  [[ $output == "No detached sessions." && ! -e args ]]
}

@test "my t rm confirms marked detached sessions together and keeps their Git worktrees" {
  git init -q -b main shop
  echo draft >shop/notes
  tmux new-session -d -s live sleep 60
  tmux_client tmux attach-session -t live
  wait_for_client live
  tmux new-session -d -s spare sleep 60
  tmux new-session -d -s review-one -c "$HOME/shop" sleep 60
  tmux set-option -t review-one @my_worktree "$HOME/shop"
  tmux new-session -d -s 'review two' sleep 60
  run -130 "$my" t rm review
  grep -Fx review args
  grep -Fx -- --multi args
  grep -F 'Tab: select multiple' args
  grep -Fx 'ctrl-v:toggle-preview' args
  grep -F 'tmux capture-pane' args
  run ! grep -aF live candidates
  cat >bin/fzf <<'SH'
#!/bin/bash
tr '\000' '\n' | grep -F review | tr '\n' '\000'
SH
  run -0 "$my" t rm <<<n
  [[ $output == *review-one* && $output == *'review two'* && $output == *'[y/N]'* && $output != *spare* ]]
  tmux has-session -t review-one
  tmux has-session -t 'review two'
  run -0 "$my" t rm <<<y
  [[ $(tmux list-sessions -F '#{session_name}') == $'live\nspare' ]]
  [[ $(git -C shop branch --show-current) == main && $(<shop/notes) == draft ]]
}

@test "my t rm rejects a forged row before confirmation" {
  tmux new-session -d -s keep sleep 60
  printf '%s\tforged\0' "$(tmux display-message -pt keep '#{session_id}')" >selection
  run -1 "$my" t rm <<<y
  [[ $output == 'Unexpected selection from fzf.' ]]
  tmux has-session -t keep
}

@test "my t rm spares a session attached while the picker is open" {
  tmux new-session -d -s review sleep 60
  ln -s candidates selection
  {
    declare -f tmux_client wait_for_client
    echo 'tmux_client tmux attach-session -t review'
    echo 'wait_for_client review'
  } >>bin/fzf
  run "$my" t rm <<<y
  [[ $output == *'[y/N]'* ]]
  wait_for_client review
}

@test "my t rm spares a reused session ID after a server restart" {
  tmux new-session -d -s review sleep 60
  ln -s candidates selection
  cat >>bin/fzf <<'SH'
tmux kill-server
tmux new-session -d -s replacement sleep 60
SH
  run -1 "$my" t rm <<<y
  [[ $output == *skipped*review* ]]
  tmux has-session -t replacement
}
