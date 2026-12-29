#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
}

pick_pane() {
  local row
  wait_for_path "$1"
  run -130 "$my" t
  row=$(tr '\000' '\n' <candidates | grep -F "$1")
  printf '%s\0%s\0' "${2-}" "$row" >selection
}

target_pane() {
  mkdir destination
  tmux new-session -d -s work -n front sleep 60
  tmux new-window -d -t work -n back sleep 60
  target=$(tmux split-window -d -t work:back -c "$HOME/destination" -P -F '#{pane_id}' sleep 60)
  pick_pane "$HOME/destination"
}

@test "my t never treats an unknown action as a session name" {
  run -2 "$my" t testing
  [[ $output == *"unknown command"* ]]
  run -1 "$my" t
  [[ -n $output && ! -e args ]]
  run ! tmux has-session
}

@test "my t skips the picker without another pane or without a repository for --here" {
  tmux new-session -d -s only sleep 60
  TMUX_PANE=$(tmux display-message -p '#{pane_id}') run -1 "$my" t
  [[ $output == *"no other panes"* && ! -e args ]]
  run -1 "$my" t go --here
  [[ $output == *"inside a Git worktree"* && ! -e args ]]
}

@test "my t rejects stale panes and forged paths returned by the picker" {
  target_pane
  tmux kill-pane -t "$target"
  run -1 "$my" t
  [[ $output == "Unexpected selection from fzf." ]]
  printf 'ctrl-y\0forged\0' >selection
  run -1 "$my" t
  [[ $output == "Unexpected selection from fzf." && ! -e clipboard ]]
}

@test "my t list distinguishes an empty server from a failed tmux command" {
  run -0 "$my" t list
  [[ $output == "No sessions." && ! -e args ]]
  tmux new-session -d -s only sleep 60
  tmux set-option -s exit-empty off
  tmux kill-session -t only
  run -0 "$my" t list
  [[ $output == "No sessions." ]]
  printf '%s\n' '#!/bin/bash' 'echo "connection failed" >&2' 'exit 1' >bin/tmux
  run -1 "$my" t list
  [[ $output == *"connection failed"* ]]
}

@test "my t list marks the current session and summarizes all windows and panes without fzf" {
  tmux new-session -d -s work sleep 60
  tmux split-window -d -t work cat
  tmux new-window -d -t work tee
  tmux new-session -d -s scratch sleep 60
  tmux_client tmux attach-session -t work
  wait_for_client work
  TMUX_PANE=$(tmux display-message -pt work '#{pane_id}') run -0 "$my" t list
  [[ ${#lines[@]} == 3 && ! -e args ]]
  [[ ${lines[0]} == *SESSION*STATUS*WINDOWS*"LAST ACTIVE"*COMMANDS* ]]
  row=$(grep -E '^\* *work +attached +2 ' <<<"$output")
  [[ $row == *sleep* && $row == *cat* && $row == *tee* ]]
  grep -E '^ +scratch +detached +1 .*sleep' <<<"$output"
}

@test "my tmux list --panes shows active and inactive panes with their commands, Git branches and paths" {
  git init -q -b feat/login "shop app"
  mkdir "shop app/sub"
  tmux new-session -d -s work -n editor -c "$HOME/shop app/sub" sleep 60
  tmux new-session -d -s scratch -n outside -c "$HOME" sleep 60
  wait_for_path "$HOME/shop app/sub"
  wait_for_path "$HOME"
  TMUX_PANE=$(tmux display-message -pt work '#{pane_id}') run -0 "$my" tmux list --panes
  [[ ${#lines[@]} == 2 && ! -e args ]]
  grep -F work <<<"$output" | grep -F editor | grep -F sleep | grep -F feat/login | grep -F "$HOME/shop app/sub"
  grep -F scratch <<<"$output" | grep -F outside | grep -F "$HOME"
}

@test "my t go --here includes sibling worktrees and detached reviews but excludes nested repos and unrelated panes" {
  git init -q -b trunk shop
  git -C shop -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C shop worktree add -qb feat/login ../feature
  git -C shop worktree add -q --detach ../review
  git init -q shop/nested
  tmux new-session -d -s main -c "$HOME/shop" sleep 60
  wait_for_path "$HOME/shop"
  for dir in feature review shop/nested; do
    tmux new-window -d -t main -c "$HOME/$dir" sleep 60
    wait_for_path "$HOME/$dir"
  done
  tmux new-session -d -s unrelated -c "$HOME" sleep 60
  cd feature || return
  run -130 "$my" t go --here login
  tr '\000' '\n' <"$HOME/candidates" >rows
  grep -Fx login "$HOME/args"
  grep -F trunk rows
  grep -F feat/login rows
  grep -F shop rows | grep -F detached | grep -F "$HOME/review"
  run ! grep -E 'nested|unrelated' rows
  [[ -z $(tmux list-clients) ]]
}

@test "Ctrl-V previews the pane and Ctrl-Y copies its path literally without attaching" {
  dir="$HOME/Lee's app; touch ran"
  mkdir "$dir"
  tmux new-session -d -s work -c "$dir" sleep 60
  pick_pane "$dir" ctrl-y
  run -0 "$my" t go
  cmp <(printf %s "$dir") clipboard
  grep -Fx 'ctrl-v:toggle-preview' args
  grep -F 'tmux capture-pane' args
  grep -F 'ctrl-y' args
  [[ ! -e ran && -z $(tmux list-clients) ]]
}

@test "my t attaches directly to the chosen inactive pane in a background window" {
  target_pane
  tmux_client "$my" t
  wait_for_client "$target"
}

@test "my t go switches an attached client across sessions and omits the calling pane" {
  tmux new-session -d -s source "$BASH" --noprofile --norc -i
  target_pane
  tmux_client tmux attach-session -t source
  wait_for_client source
  tmux send-keys -t source "'$my' t go destination" Enter
  wait_for_client "$target"
  grep -Fx destination args
  run ! grep -aF source candidates
}
