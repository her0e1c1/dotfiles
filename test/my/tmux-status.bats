#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  export PATH="$HOME/bin:${my%/*}:$PATH"
  git init -qb main shop
  mkdir shop/gcp shop/my
}

start_status() {
  tmux new-session -d -s shop -c "$HOME/shop/gcp" "$BASH" --noprofile --norc -i
  tmux set-option -t shop: @my_worktree "$HOME/shop"
  tmux source-file "$BATS_TEST_DIRNAME/../../home/.tmux.conf"
  "$REAL_TMUX" -S "$HOME/driver" -f /dev/null new-session -d -x 160 -y 24 env -u TMUX -u TMUX_PANE tmux attach-session -t shop
  wait_for_client shop
  wait_for_status 'gcp/bash'
}

wait_for_status() {
  local i line
  for ((i = 0; i < 100; i++)); do
    line=$("$REAL_TMUX" -S "$HOME/driver" capture-pane -p | tail -1)
    if [[ $line == *"$1"* && (-z ${2-} || $(tmux display-message -p '#{@my_cwd}') == "$2") ]]; then
      return
    fi
    tmux refresh-client -S
    sleep 0.05
  done
  echo "Expected $1 in $line"
  tmux list-panes -a -F '#{pane_id} #{pane_current_path} #{@my_cwd} #{@my_root} #{@my_dir}'
  return 1
}

@test "window status follows the active pane and keeps manual names in the same directory" {
  start_status
  tmux rename-window review
  tmux new-window -c "$HOME/shop/gcp" -n test "$BASH" --noprofile --norc -i
  wait_for_status 'gcp/test*'
  wait_for_status 'gcp/review-'
  tmux split-window -c "$HOME/shop/my" "$BASH" --noprofile --norc -i
  wait_for_status 'my/test*'
  tmux send-keys 'sleep 30' Enter
  wait_for_status 'my/test*'
  tmux select-pane -t :.-
  wait_for_status 'gcp/test*'
  tmux send-keys 'cd ..' Enter
  wait_for_status ':test*' "$HOME/shop"
  [[ $(tmux display-message -p '#{window_name}') == test ]]
}

@test "window status marks another checkout red and clears the color on return or outside Git" {
  git -C shop -c user.name=test -c user.email=test@example.org commit --allow-empty -qm first
  git -C shop worktree add -qb fix/login .worktrees/login
  git init -qb main shop/nested
  mkdir shop/nested/src
  start_status
  tmux rename-window review
  tmux send-keys 'cd ../.worktrees/login' Enter
  wait_for_status 'shop@fix/login/review*'
  [[ $(tmux display-message -p '#{E:window-status-current-format}') == *'#[fg=red]shop@fix/login/#[default]review'* ]]
  tmux send-keys 'cd ../../nested/src' Enter
  wait_for_status 'nested/src/review*'
  [[ $(tmux display-message -p '#{E:window-status-current-format}') == *'#[fg=red]nested/src/#[default]review'* ]]
  tmux send-keys 'cd ../../gcp' Enter
  wait_for_status 'gcp/review*'
  [[ $(tmux display-message -p '#{E:window-status-current-format}') != *'fg=red'* ]]
  tmux send-keys 'cd' Enter
  wait_for_status ':review*' "$HOME"
  [[ $(tmux display-message -p '#{E:window-status-current-format}') != *'fg=red'* ]]
}

@test "window status shortens only long paths and treats tmux and shell syntax literally" {
  local literal="\$(touch bad)"
  mkdir 'shop/12345678901234567890' 'shop/1234567890X1234567890' 'shop/日本語日本語日本語日本語日本語' 'shop/01#[fg=red]x;' "shop/$literal"
  mkdir 'shop/1234567890123456789#' 'shop/123456789#abcdefghijkl'
  start_status
  tmux rename-window maintenance
  tmux send-keys 'cd ../12345678901234567890' Enter
  wait_for_status '12345678901234567890/maintenance'
  tmux send-keys 'cd ../1234567890X1234567890' Enter
  wait_for_status '1234567890…234567890/maintenance'
  tmux send-keys 'cd ../1234567890123456789#' Enter
  wait_for_status '1234567890123456789#/maintenance'
  tmux send-keys 'cd ../123456789#abcdefghijkl' Enter
  wait_for_status '123456789#…defghijkl/maintenance'
  tmux send-keys 'cd ../日本語日本語日本語日本語日本語' Enter
  wait_for_status '日本語日本…語日本語/maintenance'
  tmux send-keys "cd '../01#[fg=red]x;'" Enter
  wait_for_status '01#[fg=red]x;/maintenance'
  tmux send-keys "cd '../$literal'" Enter
  wait_for_status "$literal/maintenance"
  [[ -z $(find "$HOME" -name bad) ]]
}

@test "window status skips unmanaged sessions and reuses a managed pane's Git result on redraw" {
  export REAL_GIT
  REAL_GIT=$(command -v git)
  cat >bin/git <<'SH'
#!/bin/bash
echo "$*" >>"$HOME/lookups"
exec "$REAL_GIT" "$@"
SH
  chmod +x bin/git
  start_status
  [[ -s lookups ]]
  cp lookups first
  tmux rename-window one
  wait_for_status 'gcp/one*'
  tmux rename-window two
  wait_for_status 'gcp/two*'
  tmux set-option -u -t shop: @my_worktree
  wait_for_status ':two*'
  tmux send-keys 'cd ../my' Enter
  wait_for_path "$HOME/shop/my"
  tmux rename-window three
  wait_for_status ':three*'
  cmp first lookups
  tmux set-option -t shop: @my_worktree "$HOME/shop"
  wait_for_status 'my/three*'
  [[ $(wc -l <lookups) -gt $(wc -l <first) ]]
}
