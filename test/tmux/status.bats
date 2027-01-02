#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  mkdir -p shop/my shop/gcp
  tmux new-session -d -s shop -n review -c "$HOME/shop/my" "$BASH" --noprofile --norc -i
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  "$REAL_TMUX" -S "$HOME/driver" -f /dev/null new-session -d -x 160 -y 24 env -u TMUX -u TMUX_PANE tmux attach-session -t shop
}

wait_for_status() {
  local i line
  for ((i = 0; i < 100; i++)); do
    line=$("$REAL_TMUX" -S "$HOME/driver" capture-pane -p | tail -1)
    [[ $line == *"$1"* ]] && return
    sleep 0.05
  done
  echo "Expected $1 in $line"
  return 1
}

@test "each window shows its active pane's directory and flags without renaming the window" {
  wait_for_status '0:my*'
  tmux new-window -c "$HOME/shop/gcp" -n test "$BASH" --noprofile --norc -i
  wait_for_status '0:my- 1:gcp*'
  tmux split-window -c "$HOME/shop" "$BASH" --noprofile --norc -i
  wait_for_status '1:shop*'
  tmux select-pane -t :.-
  wait_for_status '1:gcp*'
  [[ $(tmux display-message -p '#{window_name}') == test ]]
}

@test "cd updates the directory label and displays spaces and tmux styles literally" {
  mkdir 'shop/日本 語#[fg=red]x'
  wait_for_status '0:my*'
  tmux send-keys "cd '../日本 語#[fg=red]x'" Enter
  wait_for_status '0:日本 語#[fg=red]x*'
}
