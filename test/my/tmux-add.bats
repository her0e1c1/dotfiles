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
  wait_for_client shop
  wait_for_path "$HOME/shop"
  [[ $(tmux display-message -pt shop '#{session_path}') == "$HOME/shop" ]]
  [[ $(tmux display-message -pt shop '#{pane_current_path}') == "$HOME/shop" ]]
  [[ $(tmux show-options -qvt shop @my_worktree) == "$HOME/shop" ]]
  tmux rename-session -t shop review
  tmux new-window -t review -c "$HOME" sleep 60
  tmux detach-client -s review
  tmux_client "$my" t add .
  wait_for_client review
  [[ $(tmux list-sessions -F '#{session_name} #{session_windows}') == 'review 2' ]]
}

@test "my t add . inside tmux tags the new session even if a window of the current session shares its name" {
  tmux new-session -d -s source -n shop-dev -c "$HOME/shop" "$BASH" --noprofile --norc -i
  tmux set-option -t source: @my_worktree "$HOME/docs"
  tmux_client tmux attach-session -t source
  wait_for_client source
  tmux send-keys -t source: "'$my' t add ." Enter
  wait_for_client shop
  [[ $(tmux show-options -qvt =shop: @my_worktree) == "$HOME/shop" ]]
  [[ $(tmux show-options -qvt =source: @my_worktree) == "$HOME/docs" ]]
}

@test "my t add keeps existing sessions with the same name and passes special paths literally" {
  tmux new-session -d -s shop sleep 60
  root="$HOME/Lee's 5% #} #{session_name}/shop;"
  mkdir -p "$root"
  git init -qb main "$root"
  cd "$root" || return
  tmux_client "$my" t add .
  wait_for_client shop-2
  wait_for_path "$root"
  [[ $(tmux display-message -pt shop-2 '#{session_path}') == "$root" ]]
  [[ $(tmux display-message -pt shop-2 '#{pane_current_path}') == "$root" ]]
  [[ $(tmux show-options -qvt shop-2 @my_worktree) == "$root" ]]
  [[ -z $(tmux show-options -qvt shop @my_worktree) ]]
  tmux detach-client -s shop-2
  tmux_client "$my" t add .
  wait_for_client shop-2
}

@test "my t add . uses a detached worktree's directory" {
  git -C shop worktree add -q --detach ../pr-42
  cd pr-42 || return
  tmux_client "$my" t add .
  wait_for_client shop@pr-42
  [[ $(tmux show-options -qvt shop@pr-42 @my_worktree) == "$HOME/pr-42" ]]
}

@test "my t add opens an existing checkout wherever it lives and reuses its renamed session" {
  git -C shop worktree add -q -b feat/login "../custom path"
  cd shop || return
  tmux_client "$my" t add feat/login
  wait_for_client shop@feat/login
  [[ $(tmux show-options -qvt shop@feat/login @my_worktree) == "$HOME/custom path" ]]
  tmux rename-session -t shop@feat/login renamed
  tmux detach-client -s renamed
  tmux_client "$my" t add feat/login
  wait_for_client renamed
  [[ $(tmux list-sessions -F '#{session_name}') == renamed ]]
  [[ ! -e .worktrees && ! -e "$HOME/args" ]]
}

@test "my t add creates a new branch from the current HEAD under the main worktree" {
  git -C shop worktree add -q -b parent ../other
  cd other || return
  git -c user.name=test -c user.email=test@example.org commit -qm second --allow-empty
  tmux_client "$my" t add feat/login
  wait_for_client shop@feat/login
  dir="$HOME/shop/.worktrees/feat/login"
  wait_for_path "$dir"
  [[ $(git -C "$dir" branch --show-current) == feat/login ]]
  [[ $(git -C "$dir" rev-parse HEAD) == "$(git rev-parse parent)" ]]
  [[ $(git config branch.feat/login.base) == parent && ! -e "$HOME/args" ]]
}

@test "my t add uses a local branch before a remote with the same name" {
  cd shop || return
  git branch topic
  git -c user.name=test -c user.email=test@example.org commit -qm second --allow-empty
  git remote add origin "$HOME/not-fetched"
  git update-ref refs/remotes/origin/topic HEAD
  tmux_client "$my" t add topic
  wait_for_client shop@topic
  [[ $(git -C .worktrees/topic rev-parse HEAD) == "$(git rev-parse HEAD^)" ]]
  run -1 git config branch.topic.remote
  run -1 git config branch.topic.base
}

@test "my t add hides branches with sessions by worktree path, including their remote copies" {
  cd shop || return
  git worktree add -qb feat/login "../custom path"
  git worktree add -qb docs ../docs
  git branch local
  git update-ref refs/remotes/origin/feat/login HEAD
  git update-ref refs/remotes/origin/remote-only HEAD
  tmux new-session -d -s renamed -c "$HOME/docs" sleep 60
  tmux set-option -t renamed: @my_worktree "$HOME/custom path"
  tmux new-session -d -s shop@docs sleep 60
  tmux new-session -d -s current sleep 60
  tmux set-option -t current: @my_worktree "$HOME/shop"
  tmux_client tmux attach-session -t current
  wait_for_client current
  run -130 "$my" t add
  tr '\000' '\n' <"$HOME/candidates" | cut -f1 | sort >refs
  diff -u <(printf '%s\n' refs/heads/docs refs/heads/local refs/remotes/origin/remote-only) refs
  tmux kill-session -t renamed
  run -130 "$my" t add
  tr '\000' '\n' <"$HOME/candidates" | grep -F $'refs/heads/feat/login\t'
}

@test "my t add skips fzf when every branch has a session" {
  tmux new-session -d -s renamed sleep 60
  tmux set-option -t renamed: @my_worktree "$HOME/shop"
  cd shop || return
  run -1 "$my" t add
  [[ $output == *"my t go"* && ! -e "$HOME/args" ]]
  [[ -z $(tmux list-clients) ]]
}

@test "outside Git my t add hides a repository only when its main worktree has a session" {
  git -C shop worktree add -qb feat/login ../login
  git init -qb main docs
  mkdir -p .config/my
  printf '%s\n' "$HOME/login" "$HOME/docs" >.config/my/dirs
  tmux new-session -d -s review sleep 60
  tmux set-option -t review: @my_worktree "$HOME/login"
  tmux new-session -d -s other sleep 60
  tmux set-option -t other: @my_worktree "$HOME/docs"
  run -130 "$my" t add
  [[ $(<candidates) == "$HOME/shop" ]]
  run -130 "$my" t add --elsewhere
  [[ $(<candidates) == "$HOME/shop" ]]
  tmux new-session -d -s renamed sleep 60
  tmux set-option -t renamed: @my_worktree "$HOME/shop"
  mv args first-args
  run -1 "$my" t add
  [[ $output == *"my t go"* && ! -e args ]]
}

@test "my t add --elsewhere excludes the current repository and opens another main worktree" {
  git -C shop worktree add -qb feature ../feature
  git init -qb main docs
  git -C docs -c user.name=test -c user.email=test@example.org commit -qm first --allow-empty
  git -C docs worktree add -qb review ../review
  git init -qb main busy
  mkdir -p .config/my feature/src shop/src
  printf '%s\n' "$HOME/shop" "$HOME/feature" "$HOME/review" "$HOME/busy" >.config/my/dirs
  for dir in review busy; do
    tmux new-session -d -s "$dir" sleep 60
    tmux set-option -t "$dir:" @my_worktree "$HOME/$dir"
  done

  cd shop/src || return
  run -130 "$my" t add --elsewhere
  [[ $(<"$HOME/candidates") == "$HOME/docs" ]]
  cd "$HOME/feature/src" || return
  run -130 "$my" t add -e
  [[ $(<"$HOME/candidates") == "$HOME/docs" ]]
  printf '%s\n' "$HOME/docs" >"$HOME/selection"
  tmux_client "$my" t add -e
  wait_for_client docs
  wait_for_path "$HOME/docs"
  [[ $(tmux show-options -qvt docs @my_worktree) == "$HOME/docs" ]]
  mv "$HOME/args" "$HOME/first-args"
  run -1 "$my" t add -e
  [[ $output == *"my t go"* && ! -e "$HOME/args" ]]
}

@test "my t add --elsewhere skips fzf when no other visited repository has a main worktree" {
  git clone -q --bare shop archive.git
  git -C archive.git worktree add -q ../archive-review main
  mkdir -p .config/my
  printf '%s\n' "$HOME/shop" "$HOME/archive-review" >.config/my/dirs
  cd shop || return
  run -1 "$my" t add --elsewhere
  [[ $output == *"no other visited repositories"* && ! -e "$HOME/args" ]]
  run ! tmux has-session
}

@test "my t add --elsewhere rejects a branch or . before opening a session" {
  cd shop || return
  run -2 "$my" t add --elsewhere topic
  [[ $output == *"--elsewhere cannot be used"* ]]
  run -2 "$my" t add -e .
  [[ $output == *"--elsewhere cannot be used"* ]]
  [[ ! -e .worktrees && ! -e "$HOME/args" ]]
  run ! tmux has-session
}

@test "my t add picks local and remote branches, including main, and tracks the selected remote without fetching" {
  cd shop || return
  git remote add origin "$HOME/not-fetched"
  git remote add team "$HOME/also-not-fetched"
  git update-ref refs/remotes/origin/main HEAD
  git symbolic-ref refs/remotes/origin/HEAD refs/remotes/origin/main
  git update-ref refs/remotes/origin/feat/login HEAD
  git update-ref refs/remotes/team/feat/login HEAD
  run -130 "$my" t add
  [[ ! -e .worktrees ]]
  tr '\000' '\n' <"$HOME/candidates" >rows
  grep -Fx $'refs/heads/main\t[local]\tmain' rows
  run ! grep -F refs/remotes/origin/main rows
  run ! grep -F HEAD rows
  grep -F refs/remotes/origin/feat/login rows
  row=$(grep -F refs/remotes/team/feat/login rows)
  printf '\0%s\0' "$row" >"$HOME/selection"
  tmux_client "$my" t add
  wait_for_client shop@feat/login
  [[ $(git -C .worktrees/feat/login rev-parse --abbrev-ref '@{upstream}') == team/feat/login ]]
  run -1 git config branch.feat/login.base
}

@test "my t add refuses ambiguous remotes until one is named" {
  cd shop || return
  git remote add team "$HOME/not-fetched"
  git remote add fork "$HOME/also-not-fetched"
  git update-ref refs/remotes/team/topic HEAD
  git update-ref refs/remotes/fork/topic HEAD
  run -1 "$my" t add topic
  [[ $output == *"multiple remotes"* && ! -e .worktrees && ! -e "$HOME/args" ]]
  tmux_client "$my" t add team/topic
  wait_for_client shop@topic
  [[ $(git -C .worktrees/topic rev-parse --abbrev-ref '@{upstream}') == team/topic ]]
}

@test "my t add with an explicit remote keeps local commits when creating a worktree" {
  cd shop || return
  git remote add team "$HOME/not-fetched"
  git update-ref refs/remotes/team/topic HEAD
  git switch -q -c topic --track team/topic
  git -c user.name=test -c user.email=test@example.org commit -qm second --allow-empty
  local tip
  tip=$(git rev-parse HEAD)
  git switch -q main
  tmux_client "$my" t add team/topic
  wait_for_client shop@topic
  [[ $(git -C .worktrees/topic rev-parse HEAD) == "$tip" ]]
  [[ $(git -C .worktrees/topic rev-parse --abbrev-ref '@{upstream}') == team/topic ]]
  run -1 git config branch.topic.base
}

@test "my t add never substitutes a checkout tracking a different remote" {
  cd shop || return
  git remote add team "$HOME/not-fetched"
  git remote add origin "$HOME/also-not-fetched"
  git update-ref refs/remotes/team/topic HEAD
  git update-ref refs/remotes/origin/topic HEAD
  git worktree add -q --track -b topic ../topic origin/topic
  run -1 "$my" t add team/topic
  [[ $output == *"does not track team/topic"* ]]
  run ! tmux has-session
  tmux_client "$my" t add origin/topic
  wait_for_client shop@topic
  [[ $(tmux show-options -qvt shop@topic: @my_worktree) == "$HOME/topic" ]]
}

@test "my t add rejects invalid branches and occupied destinations without touching another checkout" {
  cd shop || return
  run -1 "$my" t add ../bad
  run -1 "$my" t add /main
  [[ ! -e .worktrees ]]
  run -2 "$my" t add one two
  [[ ! -e .worktrees ]]
  git worktree add -qb unrelated .worktrees/topic
  run ! "$my" t add topic
  [[ $(git -C .worktrees/topic branch --show-current) == unrelated ]]
  run ! git show-ref --verify refs/heads/topic
  run ! tmux has-session
}

@test "my t add uses the new checkout when a branch moved while the picker was open" {
  cat >bin/fzf <<'SH'
#!/bin/bash
set -e
row=$(cat)
git switch -qc other
git worktree add -q ../moved main
printf '\0%s\0' "$row"
SH
  cd shop || return
  tmux_client "$my" t add
  wait_for_client shop@main
  [[ $(tmux show-options -qvt shop@main @my_worktree) == "$HOME/moved" ]]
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
  cmp <(printf %s main) "$HOME/clipboard"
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
