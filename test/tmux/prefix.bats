#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
}

@test "reloading tmux switches the prefix to Alt-t, forwards it with t and keeps Alt-t for the tree" {
  tmux new-session -d -s work sleep 60
  tmux set-option -g prefix M-u
  tmux bind-key u send-prefix
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  [[ $(tmux show-options -gv prefix) == M-t ]]
  [[ $(tmux list-keys -T prefix t) == *send-prefix ]]
  [[ $(tmux list-keys -T prefix M-t) == *choose-tree ]]
  run ! tmux list-keys -T prefix u
}

@test "reloading tmux leaves Alt-s and Alt-Shift-s to Bash and keeps the prefix session chooser" {
  tmux new-session -d -s work sleep 60
  tmux bind-key -n M-s display-popup
  tmux bind-key -n M-S display-popup
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  run ! tmux list-keys -T root M-s
  run ! tmux list-keys -T root M-S
  [[ $(tmux list-keys -T prefix M-s) == *"choose-tree -s" ]]
}
