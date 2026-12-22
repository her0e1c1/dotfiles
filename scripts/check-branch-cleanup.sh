#!/bin/bash

# Test git_delete_local_branches in a throwaway repository. A wrong candidate loses uncommitted work,
# and `mise run clean` deletes with no prompt.

set -euo pipefail

root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
# Git prints resolved paths, and the macOS temporary directory is behind a link.
tmp=$(cd -- "$(mktemp -d)" && pwd -P)
trap 'rm -rf -- "$tmp"' EXIT

# Ignore the user's Git settings, and the repository that a Git hook exports.
unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
mkdir "$HOME"

# Dates commits and reflog entries, so the branches and worktrees it makes look abandoned.
long_ago() {
  GIT_AUTHOR_DATE=2020-01-01T00:00:00Z GIT_COMMITTER_DATE=2020-01-01T00:00:00Z "$@"
}

git init -q --bare -b master "$tmp/origin.git"
git clone -q "$tmp/origin.git" "$tmp/main" 2>/dev/null
cd -- "$tmp/main"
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
for dir in old-worktree old-detached open-tagged today today-detached runner; do
  touch "$tmp/$dir/untracked"
done

run() {
  local dir=$1
  shift
  (
    cd -- "$dir"
    # The real gh needs a login. The function wins over the gh that the profile puts on PATH.
    # shellcheck disable=SC2329
    gh() { echo open/tagged; }
    # The profile reads variables that may be unset, such as HOMEBREW_PREFIX.
    set +u
    # shellcheck source=../home/.config/shell/profile
    . "$root/home/.config/shell/profile" >/dev/null
    git_delete_local_branches "$@" 2>&1
  )
}

failed=0
expect() {
  local name=$1 want=$2 got=$3
  [[ "$want" == "$got" ]] && return
  echo "git_delete_local_branches: $name (- expected, + actual)" >&2
  diff -u <(echo "$want") <(echo "$got") | tail -n +4 >&2 || true
  failed=1
}

abandoned="(detached)	2020-01-01	worktree: $tmp/old-detached
old/no-reflog	2020-01-01
old/plain	2020-01-01
old/tagged	2020-01-01
old/worktree	2020-01-01	worktree: $tmp/old-worktree"

# used-by-main must not be listed (#760).
expect "preview from a linked worktree" "$abandoned" \
  "$(run "$tmp/runner/sub" | grep 2020-01-01 | LC_ALL=C sort)"
expect "preview from the main checkout" \
  "$(printf '%s\n%s' "$abandoned" "(detached)	2020-01-01	worktree: $tmp/runner" | LC_ALL=C sort)" \
  "$(run "$tmp/main" | grep 2020-01-01 | LC_ALL=C sort)"

status=0
output=$(run "$tmp/runner/sub" -y) || status=$?
expect "exit status of -y" 0 "$status"
[[ "$status" -eq 0 ]] || echo "$output" >&2
expect "branches left by -y" "master
open/tagged
today
used-by-main" "$(git for-each-ref --format='%(refname:lstrip=2)' refs/heads/)"
expect "untracked files left by -y" "open-tagged/untracked
runner/untracked
today-detached/untracked
today/untracked" "$(cd -- "$tmp" && find . -name untracked | sed 's|^\./||' | LC_ALL=C sort)"
expect "tags left by -y" "old/tagged
open/tagged" "$(git tag)"

exit "$failed"
