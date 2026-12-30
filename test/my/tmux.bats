#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
source "$BATS_TEST_DIRNAME/tmux.bash"

setup() {
  setup_tmux
}

pick_pane() {
  local row
  wait_for_path "$1"
  run -130 "$my" t --panes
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

@test "my t never treats an unknown action as a session name" {
  run -2 "$my" t testing
  [[ $output == *"unknown command"* ]]
  run -1 "$my" t go testing
  [[ $output == *"no other sessions"* && ! -e args ]]
  run ! tmux has-session
}

@test "my t opens the current worktree on an empty server unless limited by --here" {
  git init -qb main shop
  cd shop || return
  run -1 "$my" t go --here
  [[ $output == *"no other sessions"* ]]
  run ! tmux has-session
  tmux_client "$my" t
  wait_for_client shop
  [[ $(tmux show-option -qvt shop: @my_worktree) == "$HOME/shop" && ! -e "$HOME/args" ]]
}

@test "my t attaches to a sole session without fzf unless a query was given" {
  tmux new-session -d -s only sleep 60
  tmux_client "$my" t
  wait_for_client only
  [[ ! -e args && ! -e .config/my/session ]]
  run -130 "$my" t go query
  grep -Fx query args
}

@test "my t skips the picker without another session, another pane or a repository for --here" {
  tmux new-session -d -s only sleep 60
  TMUX_PANE=$(tmux display-message -p '#{pane_id}') run -1 "$my" t
  [[ $output == *"no other sessions"* && ! -e args ]]
  TMUX_PANE=$(tmux display-message -p '#{pane_id}') run -1 "$my" t --panes
  [[ $output == *"no other panes"* && ! -e args ]]
  run -1 "$my" t go --here
  [[ $output == *"inside a Git worktree"* && ! -e args ]]
}

@test "my t uses the tagged worktree or active pane and only offers linked sessions with --worktree" {
  git init -qb main shop
  git -C shop -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C shop worktree add -qb feat/login ../feature
  git init -qb main shop/nested
  mkdir shop/src
  tmux new-session -d -s renamed -c "$HOME" sleep 60
  tmux set-option -t renamed: @my_worktree "$HOME/feature"
  tmux new-session -d -s manual -c "$HOME" sleep 60
  tmux new-window -t manual -c "$HOME/shop/src" sleep 60
  tmux new-session -d -s outside -c "$HOME/shop/nested" sleep 60
  tmux new-window -d -t outside -c "$HOME/shop" sleep 60
  wait_for_path "$HOME/shop/src"
  wait_for_path "$HOME/shop/nested"
  cd shop || return
  run -130 "$my" t
  tr '\000' '\n' <"$HOME/candidates" >rows
  [[ $(grep -c sleep rows) == 2 ]]
  run ! grep -F renamed rows
  run -130 "$my" t --worktree
  [[ $(tr '\000' '\n' <"$HOME/candidates" | grep -c sleep) == 3 ]]
  run -0 "$my" t list
  [[ $output == *renamed* ]]
  run -130 "$my" t go --here manual
  tr '\000' '\n' <"$HOME/candidates" >rows
  [[ $(grep -c sleep rows) == 1 ]]
  grep -F manual rows
  run -130 "$my" t go --here --worktree
  tr '\000' '\n' <"$HOME/candidates" >rows
  [[ $(grep -c sleep rows) == 2 ]]
  run ! grep -F outside rows
  grep -F 'tmux capture-pane' "$HOME/args"
  grep -Fx 'ctrl-v:toggle-preview' "$HOME/args"
  printf 'ctrl-y\0%s\0' "$(grep -F renamed rows)" >"$HOME/selection"
  run -0 "$my" t go --here --worktree
  cmp <(printf %s "$HOME/feature") "$HOME/clipboard"
  printf 'ctrl-y\0%s\0' "$(grep -F manual rows)" >"$HOME/selection"
  run -0 "$my" t go --here --worktree
  cmp <(printf %s "$HOME/shop/src") "$HOME/clipboard"
  [[ -z $(tmux list-clients) && ! -e "$HOME/.config/my/session" ]]
}

@test "my t --elsewhere requires a repository, conflicts with --here and never starts a session" {
  run -1 "$my" t --elsewhere
  [[ $output == *"inside a Git worktree"* && ! -e args ]]
  git init -qb main shop
  cd shop || return
  run -2 "$my" t --here --elsewhere
  run -2 "$my" t go --elsewhere --here
  run -1 "$my" t go --elsewhere
  [[ $output == *"no other sessions"* && ! -e "$HOME/args" ]]
  run ! tmux has-session
}

@test "my t --elsewhere limits sessions and panes to other repositories, including linked panes by default" {
  for dir in shop shop/nested; do
    git init -qb main "$dir"
    git -C "$dir" -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  done
  git -C shop worktree add -qb feature ../feature
  git -C shop/nested worktree add -q --detach ../../review
  for dir in shop feature shop/nested; do
    tmux new-session -d -s "${dir##*/}" -c "$HOME/$dir" sleep 60
    wait_for_path "$HOME/$dir"
  done
  tmux new-session -d -s scratch -c "$HOME" sleep 60
  tmux new-session -d -s renamed -c "$HOME" sleep 60
  tmux set-option -t renamed: @my_worktree "$HOME/review"
  tmux new-window -d -t shop -c "$HOME/review" sleep 60
  wait_for_path "$HOME/review"
  cd feature || return

  run -130 "$my" t go -e nested
  tr '\000' '\n' <"$HOME/candidates" >rows
  [[ $(grep -c . rows) == 1 ]]
  grep -F nested rows
  run -130 "$my" t -e --worktree
  tr '\000' '\n' <"$HOME/candidates" >rows
  [[ $(grep -c . rows) == 2 ]]
  grep -F nested rows
  grep -F renamed rows

  run -130 "$my" t --panes --elsewhere
  tr '\000' '\n' <"$HOME/candidates" >rows
  [[ $(grep -c . rows) == 2 ]]
  grep -E 'nested +main +sleep +nested:.* \.$' rows
  grep -E 'nested +\(detached\) +sleep +shop:.* \.$' rows
  run -130 "$my" t go --panes --elsewhere --worktree
  diff -u rows <(tr '\000' '\n' <"$HOME/candidates")
}

@test "my t switches sessions, omits the calling session and resumes the active pane" {
  git init -qb main shop
  tmux new-session -d -s source "$BASH" --noprofile --norc -i
  tmux new-session -d -s work sleep 60
  tmux set-option -t work: @my_worktree "$HOME/shop"
  active=$(tmux split-window -t work -P -F '#{pane_id}' cat)
  tmux new-session -d -s scratch sleep 60
  tmux_client tmux attach-session -t source
  wait_for_client source
  TMUX_PANE=$(tmux display-message -pt source '#{pane_id}') run -130 "$my" t
  tr '\000' '\n' <candidates >rows
  run ! grep -F source rows
  grep -F scratch rows
  [[ $(grep -c work rows) == 1 ]]
  printf '\0%s\0' "$(grep -F work rows)" >selection
  tmux send-keys -t source "'$my' t go work" Enter
  wait_for_client "$active"
  grep -Fx work args
  grep -Fx "$HOME/shop" .config/my/session
}

@test "my t rejects forged session selections before attaching or copying a path" {
  tmux new-session -d -s work sleep 60
  tmux new-session -d -s scratch sleep 60
  printf 'ctrl-y\0forged\0' >selection
  run -1 "$my" t
  [[ $output == "Unexpected selection from fzf." && ! -e clipboard && -z $(tmux list-clients) ]]
}

@test "my t --panes rejects stale panes and forged paths returned by the picker" {
  target_pane
  tmux kill-pane -t "$target"
  run -1 "$my" t --panes
  [[ $output == "Unexpected selection from fzf." ]]
  printf 'ctrl-y\0forged\0' >selection
  run -1 "$my" t --panes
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
  [[ ${#lines[@]} == 3 && ! -e args ]]
  grep -E '^REPO +BRANCH +COMMAND +LOCATION +WINDOW +DIR$' <<<"${lines[0]}"
  grep -E '^shop app +feat/login +sleep +work:0\.0 +editor +sub$' <<<"$output"
  grep -E '^- +- +sleep +scratch:0\.0 +outside +' <<<"$output" | grep -F "$HOME"
  header=${lines[0]}
  run -130 "$my" t --panes
  grep -Fx "$header" args
}

@test "my t go --panes --here includes sibling worktrees and detached reviews but excludes nested repos and unrelated panes" {
  git init -q -b trunk shop
  git -C shop -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C shop worktree add -qb feat/login ../feature
  git -C shop worktree add -q --detach ../review
  mkdir -p feature/src/auth
  git init -q shop/nested
  tmux new-session -d -s main -c "$HOME/shop" sleep 60
  wait_for_path "$HOME/shop"
  for dir in feature/src/auth review shop/nested; do
    tmux new-window -d -t main -c "$HOME/$dir" sleep 60
    wait_for_path "$HOME/$dir"
  done
  tmux new-session -d -s unrelated -c "$HOME" sleep 60
  cd feature || return
  run -130 "$my" t go --panes --here login
  tr '\000' '\n' <"$HOME/candidates" >rows
  grep -Fx login "$HOME/args"
  grep -E 'shop +trunk +sleep .* \.$' rows
  grep -E 'shop +feat/login +sleep .* src/auth$' rows
  grep -E 'shop +\(detached\) +sleep .* \.$' rows
  run ! grep -E 'nested|unrelated' rows
  printf 'ctrl-y\0%s\0' "$(grep -F feat/login rows)" >"$HOME/selection"
  run -0 "$my" t go --panes --here login
  cmp <(printf %s "$HOME/feature/src/auth") "$HOME/clipboard"
  [[ -z $(tmux list-clients) ]]
}

@test "Ctrl-V previews the pane and Ctrl-Y copies its path literally without attaching" {
  dir="$HOME/Lee's app; touch ran"
  mkdir "$dir"
  tmux new-session -d -s work -c "$dir" sleep 60
  pick_pane "$dir" ctrl-y
  run -0 "$my" t go --panes
  cmp <(printf %s "$dir") clipboard
  grep -Fx 'ctrl-v:toggle-preview' args
  grep -F 'tmux capture-pane' args
  grep -F 'ctrl-y' args
  [[ ! -e ran && -z $(tmux list-clients) ]]
}

@test "my t --panes attaches directly to the chosen inactive pane in a background window" {
  target_pane
  tmux_client "$my" t --panes
  wait_for_client "$target"
}

@test "my t go --panes switches an attached client across sessions and omits the calling pane" {
  tmux new-session -d -s source "$BASH" --noprofile --norc -i
  TMUX_PANE=$(tmux display-message -pt source '#{pane_id}') target_pane
  tmux_client tmux attach-session -t source
  wait_for_client source
  tmux send-keys -t source "'$my' t go --panes destination" Enter
  wait_for_client "$target"
  grep -Fx destination args
  run ! grep -aF source candidates
}
