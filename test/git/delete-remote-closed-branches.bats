#!/usr/bin/env bats

# Test git_delete_remote_closed_branches against a throwaway origin. A wrong candidate deletes a
# branch on GitHub, and -y asks nothing.

setup() {
  tmp=$BATS_TEST_TMPDIR

  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"

  git init -q --bare -b master "$tmp/origin.git"
  git clone -q "$tmp/origin.git" "$tmp/main" 2>/dev/null
  cd -- "$tmp/main" || return
  git commit -q --allow-empty -m first
  local old new branch
  old=$(git rev-parse HEAD)
  git push -q origin master
  for branch in finished stack-base stack-top reopened fork-name pushed-later pushed-meanwhile; do
    git push -q origin "master:refs/heads/$branch"
  done
  git commit -q --allow-empty -m second
  new=$(git rev-parse HEAD)
  git push -q origin master:pushed-later

  # The pull requests on GitHub, as "<state> <repository of the head> <head> <base> <head commit>".
  export PULL_REQUESTS="$tmp/pull-requests.json" NEW_COMMIT="$new" ORIGIN="$tmp/origin.git"
  jq -Rn '[inputs | split(" ") | {state: .[0], headRepository: {nameWithOwner: .[1]},
    headRefName: .[2], baseRefName: .[3], headRefOid: .[4]}]' >"$PULL_REQUESTS" <<LIST
closed me/app finished master $old
closed me/app stack-base master $old
open me/app stack-top stack-base $old
closed me/app reopened master $old
open me/app reopened master $old
closed someone/app fork-name master $old
closed me/app pushed-later master $old
closed me/app pushed-meanwhile master $old
LIST
}

# Runs the function in the clone. /bin/bash is Bash 3.2 on macOS, while bats runs in the first bash
# on PATH. Functions win over the commands that the profile puts on PATH.
delete_remote_closed_branches() {
  # shellcheck disable=SC2016
  /bin/bash -c '
    # Like the real gh, returns only the fields that --json names.
    gh() {
      [[ "$1" != repo ]] || { echo me/app; return; }
      local state fields filter
      while [[ $# -gt 0 ]]; do
        case "$1" in
        --state) state=$2 ;;
        --json) fields=$2 ;;
        --jq) filter=$2 ;;
        esac
        shift
      done
      jq --arg state "$state" --arg fields "$fields" "[.[] | select(.state == \$state)
        | with_entries(select(.key | IN(\$fields | split(\",\")[])))]" "$PULL_REQUESTS" |
        jq -r "$filter"
    }
    # Someone pushes to pushed-meanwhile right after the function lists the remote branches.
    git() {
      command git "$@" || return
      [[ "$1" != ls-remote ]] ||
        command git -C "$ORIGIN" update-ref refs/heads/pushed-meanwhile "$NEW_COMMIT"
    }
    . "$0" >/dev/null
    git_delete_remote_closed_branches "$@"
  ' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

expect_only_finished_deleted() {
  diff -u -L "expected" -L "actual" - \
    <(git -C "$ORIGIN" for-each-ref --format='%(refname:lstrip=2)' refs/heads/) <<'BRANCHES'
fork-name
master
pushed-later
pushed-meanwhile
reopened
stack-base
stack-top
BRANCHES
}

@test "-y deletes only the closed branch that no open pull request uses" {
  delete_remote_closed_branches -y
  expect_only_finished_deleted
}

@test "the answer y to every question deletes the same branch" {
  yes | delete_remote_closed_branches
  expect_only_finished_deleted
}

@test "the answer n keeps every branch" {
  yes n | delete_remote_closed_branches
  git -C "$ORIGIN" rev-parse --verify refs/heads/finished
}
