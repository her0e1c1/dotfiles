#!/usr/bin/env bats

# Test git_delete_local_branches in a throwaway repository. A wrong candidate loses uncommitted work,
# and `mise run clean` deletes with no prompt.

setup() {
  # Git prints resolved paths, and the macOS temporary directory is behind a link.
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"

  git init -q --bare -b master "$tmp/origin.git"
  git clone -q "$tmp/origin.git" "$tmp/main" 2>/dev/null
  cd -- "$tmp/main" || return
  long_ago git commit -q --allow-empty -m first
  git push -q origin master
  git remote set-head origin master
  long_ago git switch -q -c used-by-main

  long_ago git branch old/plain
  long_ago git worktree add -q -b old/worktree "$tmp/old-worktree" 2>/dev/null
  long_ago git worktree add -q --detach "$tmp/old-detached"
  # A tag of the same name makes Git's short branch name ambiguous (#673).
  long_ago git branch old/tagged
  git tag old/tagged
  long_ago git worktree add -q -b open/tagged "$tmp/open-tagged" 2>/dev/null
  git tag open/tagged
  # Started today from an old commit (#725).
  git worktree add -q -b today "$tmp/today" 2>/dev/null
  git worktree add -q --detach "$tmp/today-detached"
  git -c core.logAllRefUpdates=false branch old/no-reflog
  # The function runs from here (#674).
  long_ago git worktree add -q --detach "$tmp/runner"
  mkdir "$tmp/runner/sub"
  local dir
  for dir in old-worktree old-detached open-tagged today today-detached runner; do
    touch "$tmp/$dir/untracked"
  done

  # used-by-main must not be listed (#760).
  abandoned="(detached)	2020-01-01	worktree: $tmp/old-detached
old/no-reflog	2020-01-01
old/plain	2020-01-01
old/tagged	2020-01-01
old/worktree	2020-01-01	worktree: $tmp/old-worktree"
}

# Dates commits and reflog entries, so the branches and worktrees it makes look abandoned.
long_ago() {
  GIT_AUTHOR_DATE=2020-01-01T00:00:00Z GIT_COMMITTER_DATE=2020-01-01T00:00:00Z "$@"
}

# Runs the function from the directory $1. /bin/bash is Bash 3.2 on macOS, while bats runs in the
# first bash on PATH. The real gh needs a login, and a function wins over the gh that the profile
# puts on PATH.
delete_local_branches_from() {
  (
    cd -- "$1" || exit
    shift
    # shellcheck disable=SC2016
    /bin/bash -c '
      gh() { echo open/tagged; }
      . "$0" >/dev/null
      git_delete_local_branches "$@"
    ' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@" 2>&1
  )
}

# Compare with this instead of [[ ]]. In Bash 3.2, bats misses a false [[ ]] that is not the last
# command of a test.
expect() {
  local name=$1 want=$2 got=$3
  diff -u -L "$name: expected" -L "$name: actual" <(echo "$want") <(echo "$got")
}

@test "preview from a linked worktree lists the abandoned branches and worktrees" {
  expect "preview" "$abandoned" \
    "$(delete_local_branches_from "$tmp/runner/sub" | grep 2020-01-01 | LC_ALL=C sort)"
}

@test "preview from the main checkout also lists the abandoned worktree it does not run in" {
  expect "preview" \
    "$(printf '%s\n%s' "$abandoned" "(detached)	2020-01-01	worktree: $tmp/runner" | LC_ALL=C sort)" \
    "$(delete_local_branches_from "$tmp/main" | grep 2020-01-01 | LC_ALL=C sort)"
}

@test "-y deletes what the preview lists and keeps the rest" {
  # bats prints this output when the test fails.
  delete_local_branches_from "$tmp/runner/sub" -y

  expect "branches" "master
open/tagged
today
used-by-main" "$(git for-each-ref --format='%(refname:lstrip=2)' refs/heads/)"
  expect "untracked files" "open-tagged/untracked
runner/untracked
today-detached/untracked
today/untracked" "$(cd -- "$tmp" && find . -name untracked | sed 's|^\./||' | LC_ALL=C sort)"
  expect "tags" "old/tagged
open/tagged" "$(git tag)"
}
