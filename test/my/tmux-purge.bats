#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
}

@test "my t purge skips confirmation on an empty server and reports connection failures" {
  run -0 "$my" t purge
  [[ $output == 'No sessions.' && ! -e args ]]
  run ! tmux has-session
  printf '%s\n' '#!/bin/bash' 'echo "connection failed" >&2' 'exit 1' >bin/tmux
  run -1 "$my" t purge
  [[ $output == *'connection failed'* && $output != *'[y/N]'* ]]
}

@test "my tmux purge previews attached and detached sessions once and keeps worktrees and restore data" {
  git init -qb main shop
  git -C shop -c user.name=test -c user.email=test@example.org commit -qm initial --allow-empty
  git -C shop worktree add -qb topic ../linked
  echo draft >shop/notes
  mkdir -p .config/my
  printf '%s\n' "$HOME/shop" "$HOME/other" >.config/my/session
  tmux new-session -d -s live sleep 60
  tmux_client tmux attach-session -t live
  wait_for_client live
  tmux new-session -d -s 'shop review' -c "$HOME/shop" sleep 60
  tmux set-option -t 'shop review' @my_worktree "$HOME/shop"
  tmux new-session -d -s topic -c "$HOME/linked" sleep 60
  tmux set-option -t topic @my_worktree "$HOME/linked"
  run -0 "$my" tmux purge <<<n
  grep -E 'live +attached' <<<"$output"
  grep -E 'shop review +detached' <<<"$output"
  grep -E 'topic +detached' <<<"$output"
  [[ $output == *'disconnect clients'*'stop their processes'*'[y/N]'* && ! -e args ]]
  [[ $(grep -Fc '[y/N]' <<<"$output") == 1 ]]
  run -0 "$my" t purge </dev/null
  run -2 "$my" t purge --yes <<<y
  run -2 "$my" t purge -y <<<y
  run -2 "$my" t purge extra <<<y
  [[ $(tmux list-sessions -F '#{session_name}') == $'live\nshop review\ntopic' ]]
  run -0 "$my" t purge <<<y
  run ! tmux has-session
  [[ $(git -C shop branch --show-current) == main && $(<shop/notes) == draft ]]
  [[ $(git -C linked branch --show-current) == topic ]]
  cmp <(printf '%s\n' "$HOME/shop" "$HOME/other") .config/my/session
  tmux_client "$my" t restore
  wait_for_client shop
  wait_for_path "$HOME/shop"
}

@test "my t purge from inside tmux closes the calling session last" {
  tmux new-session -d -s caller "$BASH" --noprofile --norc -i
  tmux new-session -d -s other sleep 60
  tmux_client tmux attach-session -t caller
  wait_for_client caller
  tmux send-keys -t caller "'$my' t purge <<<y 2>prompt" Enter
  for ((i = 0; i < 100; i++)); do
    tmux has-session 2>/dev/null || break
    sleep 0.05
  done
  grep -E '^\* *caller +attached' prompt
  run ! tmux has-session
}

confirm_after() {
  local i
  for ((i = 0; i < 100; i++)); do
    if grep -Fq '[y/N]' prompt; then
      "$@" && echo y
      return
    fi
    sleep 0.05
  done
  return 1
}

purge_while() {
  "$my" t purge 2>prompt < <(confirm_after "$@")
}

@test "my t purge spares sessions created during confirmation" {
  tmux new-session -d -s original sleep 60
  run -0 purge_while tmux new-session -d -s late sleep 60
  [[ $(tmux list-sessions -F '#{session_name}') == late ]]
}

restart_server() {
  tmux kill-server
  tmux new-session -d -s replacement sleep 60
}

@test "my t purge refuses reused session IDs after a server restart" {
  tmux new-session -d -s original sleep 60
  run -1 purge_while restart_server
  grep -F 'skipped "original"' prompt
  tmux has-session -t replacement
}
