#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
  git init -qb main shop
  git -C shop -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
}

@test "my t start is no longer an action" {
  run -2 "$my" t start
  [[ $output == *"unknown command"* && ! -e args ]]
}

@test "my t add . creates at the root, then reuses the same session after a rename and a directory change" {
  mkdir shop/src
  cd shop/src || return
  tmux_client "$my" t add .
  wait_for_client shop-main
  wait_for_path "$HOME/shop"
  [[ $(tmux display-message -pt shop-main '#{pane_current_path}') == "$HOME/shop" ]]
  [[ $(tmux show-options -qvt shop-main @my_worktree) == "$HOME/shop" ]]
  tmux rename-session -t shop-main review
  tmux new-window -t review -c "$HOME" sleep 60
  tmux detach-client -s review
  tmux_client "$my" t add .
  wait_for_client review
  [[ $(tmux list-sessions -F '#{session_name} #{session_windows}') == 'review 2' ]]
}

@test "my t add . inside tmux tags the new session even if a window of the current session shares its name" {
  tmux new-session -d -s source -n shop-main-dev -c "$HOME/shop" "$BASH" --noprofile --norc -i
  tmux set-option -t source: @my_worktree "$HOME/docs"
  tmux_client tmux attach-session -t source
  wait_for_client source
  tmux send-keys -t source: "'$my' t add ." Enter
  wait_for_client shop-main
  [[ $(tmux show-options -qvt =shop-main: @my_worktree) == "$HOME/shop" ]]
  [[ $(tmux show-options -qvt =source: @my_worktree) == "$HOME/docs" ]]
}

@test "my t add keeps existing sessions with the same name and passes special paths literally" {
  tmux new-session -d -s shop-main sleep 60
  root="$HOME/Lee's 5% #} #{session_name}/shop;"
  mkdir -p "$root"
  git init -qb main "$root"
  cd "$root" || return
  tmux_client "$my" t add .
  wait_for_client shop-main-2
  wait_for_path "$root"
  [[ $(tmux display-message -pt shop-main-2 '#{pane_current_path}') == "$root" ]]
  [[ $(tmux show-options -qvt shop-main-2 @my_worktree) == "$root" ]]
  [[ -z $(tmux show-options -qvt shop-main @my_worktree) ]]
  tmux detach-client -s shop-main-2
  tmux_client "$my" t add .
  wait_for_client shop-main-2
}

@test "my t add offers unclaimed worktrees across visited repositories and skips a renamed session" {
  git -C shop worktree add -q --detach ../pr-42
  git init -qb other docs
  mkdir -p .config/my
  echo "$HOME/docs" >.config/my/dirs
  tmux new-session -d -s renamed sleep 60
  tmux set-option -t renamed @my_worktree "$HOME/shop"
  cd shop || return
  run -130 "$my" t add pr-42
  grep -Fx pr-42 "$HOME/args"
  tr '\000' '\n' <"$HOME/candidates" >rows
  run ! grep -F "$HOME/shop" rows
  grep -F other rows | grep -F "$HOME/docs"
  row=$(grep -F detached rows | grep -F shop | grep -F "$HOME/pr-42")
  printf '\0%s\0' "$row" >"$HOME/selection"
  tmux_client "$my" t add pr-42
  wait_for_client shop-pr-42
  [[ $(tmux show-options -qvt shop-pr-42 @my_worktree) == "$HOME/pr-42" ]]
}

@test "my t add skips fzf when every worktree already has a session" {
  tmux new-session -d -s review sleep 60
  tmux set-option -t review @my_worktree "$HOME/shop"
  cd shop || return
  run -1 "$my" t add
  [[ $output == *"no available Git worktrees"* && ! -e "$HOME/args" ]]
  [[ -z $(tmux list-clients) ]]
}

@test "my t add reuses a session created while the picker was open" {
  cat >bin/fzf <<'SH'
#!/bin/bash
row=$(cat)
tmux new-session -d -s review sleep 60
tmux set-option -t review @my_worktree "$HOME/shop"
printf '\0%s\0' "$row"
SH
  cd shop || return
  tmux_client "$my" t add
  wait_for_client review
  [[ $(tmux list-sessions -F '#{session_name}') == review ]]
}

@test "my t add supports Ctrl-Y and refuses unexpected selections without starting a session" {
  cd shop || return
  run -130 "$my" t add
  printf 'ctrl-y\0%s\0' "$(<"$HOME/candidates")" >"$HOME/selection"
  run -0 "$my" tmux add
  cmp <(printf %s "$HOME/shop") "$HOME/clipboard"
  printf '\0new\t%s\0' "$HOME" >"$HOME/selection"
  run -1 "$my" t add
  [[ $output == "Unexpected selection from fzf." ]]
  run ! tmux has-session
}

@test "my t add . outside a worktree does not start a session" {
  run -1 "$my" t add .
  [[ $output == *"inside a Git worktree"* && ! -e args ]]
  run ! tmux has-session
}
