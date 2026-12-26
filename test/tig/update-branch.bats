#!/usr/bin/env bats

# Press r in Tig's refs view in a throwaway clone. Moving a branch that a worktree has checked out
# leaves that worktree's files behind, and committing them reverts the remote's changes.

setup() {
  # Git prints resolved paths, and the macOS temporary directory is behind a link.
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  # Ignore the user's Git and Tig settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  export TIGRC_SYSTEM='' TIGRC_USER="$BATS_TEST_DIRNAME/../../home/.tigrc"
  mkdir "$HOME"

  # Git allows this branch name, which a shell would run as a command.
  # shellcheck disable=SC2016
  unsafe='run$(touch${IFS}ran)'
  git init -q --bare -b master "$tmp/origin.git"
  git clone -q "$tmp/origin.git" "$tmp/main" 2>/dev/null
  cd -- "$tmp/main" || return
  echo first >file
  git add file
  git commit -q -m first
  git tag tagged
  local branch
  for branch in topic unused "$unsafe"; do
    git branch -q "$branch"
  done
  git push -q origin --all
  git worktree add -q "$tmp/linked" topic 2>/dev/null

  # The remote gets a second commit on every branch.
  git clone -q "$tmp/origin.git" "$tmp/other"
  cd -- "$tmp/other" || return
  echo second >>file
  git commit -q -a -m second
  for branch in master topic unused remote-only "$unsafe"; do
    git push -q origin "HEAD:refs/heads/$branch"
  done
  # A tag with the name of a branch makes the short name ambiguous.
  git push -q origin master~:refs/tags/unused

  cd -- "$tmp/linked" || return
}

teardown() {
  in_tmux kill-server 2>/dev/null || true
}

in_tmux() {
  env -u TMUX tmux -S "$tmp/tmux" -f /dev/null "$@"
}

# Waits until the screen contains $1, and keeps the screen in $screen.
wait_for() {
  local i
  for ((i = 0; i < 100; i++)); do
    screen=$(in_tmux capture-pane -p)
    [[ $screen == *"$1"* ]] && return
    sleep 0.1
  done
  echo "the screen never showed: $1"
  echo "$screen"
  return 1
}

# Selects the ref that matches $1 in the refs view, presses r, and keeps Git's output in $screen.
press_r_on() {
  # Wide enough to show Git's messages with their paths on one line.
  in_tmux new-session -d -x 300 -y 40 'tig refs'
  wait_for '[refs]'
  in_tmux send-keys -l "/$1"
  in_tmux send-keys Enter
  # Tig drops a key that arrives before its search prompt closes.
  wait_for " matches '$1'"
  in_tmux send-keys r
  wait_for 'Press Enter to continue'
  in_tmux kill-server
  echo "$screen"
}

# Expects only the local branches $@ to have the remote's second commit.
expect_updated() {
  local expected actual
  expected=$(printf '%s\n' "$@" | LC_ALL=C sort)
  actual=$(git for-each-ref --format='%(contents:subject) %(refname:lstrip=2)' refs/heads/ |
    sed -n 's/^second //p' | LC_ALL=C sort)
  diff -u -L expected -L actual <(echo "$expected") <(echo "$actual")
}

@test "r refuses a branch that another worktree has checked out" {
  press_r_on 'master$'
  [[ $screen == *"refusing to fetch into branch 'refs/heads/master' checked out at '$tmp/main'"* ]]
  expect_updated
  [[ -z $(git -C "$tmp/main" status --short) && -z $(git status --short) ]]
}

@test "r fast-forwards only the selected branch when no worktree has it" {
  press_r_on 'unused$'
  expect_updated unused
  [[ $(<file) == first && -z $(git status --short) ]]
}

@test "r fast-forwards the current branch with its files" {
  press_r_on 'topic$'
  expect_updated topic
  [[ $(<file) == $'first\nsecond' && -z $(git status --short) ]]
}

@test "r creates the local branch of a remote branch and leaves the current branch" {
  git fetch -q
  press_r_on 'origin/remote-only$'
  expect_updated remote-only
}

@test "r keeps a local commit that the remote lacks" {
  local mine
  mine=$(git commit-tree -p unused -m mine 'unused^{tree}')
  git update-ref refs/heads/unused "$mine"
  press_r_on 'unused$'
  [[ $screen == *"(non-fast-forward)"* && $(git rev-parse refs/heads/unused) == "$mine" ]]
}

@test "r changes nothing on a tag, also when HEAD is detached" {
  press_r_on 'tagged$'
  expect_updated
  git switch -q --detach
  press_r_on 'tagged$'
  expect_updated
  [[ $(<file) == first ]]
}

@test "r does not run a command in a branch name" {
  press_r_on 'run.*ran.$'
  expect_updated "$unsafe"
  [[ ! -e ran ]]
}
