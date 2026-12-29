#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  git init -qb main shop
  git -C shop -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C shop worktree add -qb feat/login "../login screen"
  mkdir -p .config/my
  saved="$HOME/.config/my/session"
}

@test "outside Git add offers each visited repository once and opens its main worktree" {
  git init -qb main docs
  mkdir "login screen/subdir"
  printf '%s\n' "$HOME/login screen/subdir" "$HOME/docs" "$HOME/login screen" "$HOME" >.config/my/dirs
  run -130 "$my" t add
  diff -u <(printf '%s\n' "$HOME/shop" "$HOME/docs") candidates
  grep -Fx 'Repository > ' args
  printf '%s\n' "$HOME/shop" >selection
  tmux_client "$my" t add
  wait_for_client shop
  wait_for_path "$HOME/shop"
  [[ $(<"$saved") == "$HOME/shop" ]]
}

@test "restore recreates only saved worktrees after a server restart and enters the last one used" {
  cd shop || return
  tmux_client "$my" t add .
  wait_for_client shop
  tmux detach-client -s shop
  tmux_client "$my" t add feat/login
  wait_for_client shop@feat/login
  diff -u <(printf '%s\n' "$HOME/login screen" "$HOME/shop") "$saved"
  tmux send-keys -t shop@feat/login: "'$my' t go" Enter
  wait_for_client shop
  tmux kill-server
  diff -u <(printf '%s\n' "$HOME/shop" "$HOME/login screen") "$saved"
  git worktree add -qb unused ../unused
  cd "$HOME" || return
  tmux_client "$my" t restore
  wait_for_client shop
  wait_for_path "$HOME/login screen"
  wait_for_path "$HOME/shop"
  [[ $(tmux list-sessions -F '#{session_name}') == $'shop\nshop@feat/login' ]]
  [[ $(tmux show-options -qvt shop@feat/login: @my_worktree) == "$HOME/login screen" ]]
  [[ ! -e args ]]
}

@test "restore skips missing, unregistered and duplicate paths and keeps renamed sessions" {
  mkdir shop/subdir
  printf '%s\n' "$HOME/gone" "$HOME/shop/subdir" "$HOME/login screen" "$HOME/login screen" "$HOME/shop" >"$saved"
  tmux new-session -d -s review -c "$HOME" sleep 60
  tmux set-option -t review: @my_worktree "$HOME/login screen"
  tmux new-session -d -s shop sleep 60
  tmux_client "$my" t restore
  wait_for_client review
  [[ $(tmux list-sessions -F '#{session_name}') == $'review\nshop\nshop-2' ]]
  [[ $(tmux show-options -qvt shop-2: @my_worktree) == "$HOME/shop" ]]
  [[ ! -e gone && ! -e args ]]
}

@test "rm only forgets sessions after a confirmed close, and restore leaves other worktrees available" {
  printf '%s\n' "$HOME/shop" "$HOME/login screen" >"$saved"
  tmux new-session -d -s shop sleep 60
  tmux set-option -t shop: @my_worktree "$HOME/shop"
  ln -s candidates selection
  run -0 "$my" t rm <<<n
  grep -Fx "$HOME/shop" "$saved"
  run -0 "$my" t rm <<<y
  [[ $output != *"history"* && $(<"$saved") == "$HOME/login screen" ]]
  tmux_client "$my" t restore
  wait_for_client shop@feat/login
  [[ $(tmux list-sessions -F '#{session_name}') == shop@feat/login ]]
}

@test "restore with no saved worktrees leaves the server stopped" {
  run -0 "$my" t restore
  [[ $output == *"No saved worktrees"* && ! -e args ]]
  run ! tmux has-session
}
