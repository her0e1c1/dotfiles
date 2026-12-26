#!/usr/bin/env bats

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  source "$BATS_TEST_DIRNAME/../../my/my.sh"

  main="$tmp/parent dir/main"
  mkdir -p "$main"
  git init -q -b master "$main"
  cd -- "$main" || return
  git commit -q --allow-empty -m first
}

wt() {
  my wt "$@"
}

branch() {
  git -C "$1" branch --show-current
}

@test "a new name makes a branch from HEAD, records its base and enters it" {
  wt topic
  [[ "$PWD" == "$main/.worktrees/topic" ]]
  [[ "$(branch .)" == topic ]]
  [[ "$(git config branch.topic.base)" == master ]]
}

@test "the same name enters the worktree again" {
  wt topic
  cd -- "$main"
  wt topic
  [[ "$PWD" == "$main/.worktrees/topic" ]]
  [[ "$(git worktree list --porcelain | grep -c '^worktree ')" == 2 ]]
}

@test "a worktree made from a linked worktree goes under the main one" {
  wt parent
  git commit -q --allow-empty -m second
  wt child
  [[ "$PWD" == "$main/.worktrees/child" ]]
  [[ "$(git config branch.child.base)" == parent ]]
  [[ "$(git rev-parse HEAD)" == "$(git rev-parse parent)" ]]
}

@test "a name with a slash keeps the slash in the branch" {
  wt feat/topic
  [[ "$PWD" == "$main/.worktrees/feat/topic" ]]
  [[ "$(branch .)" == feat/topic ]]
}

@test "an existing local branch is checked out and gets no base" {
  git branch old
  wt old
  [[ "$(branch .)" == old ]]
  run git config branch.old.base
  [[ "$status" == 1 ]]
}

@test "a branch that only origin has is tracked" {
  git remote add origin "$tmp/nowhere"
  git update-ref refs/remotes/origin/remote-only HEAD
  wt remote-only
  [[ "$(git rev-parse --abbrev-ref '@{upstream}')" == origin/remote-only ]]
}

@test "a detached HEAD records no base" {
  git checkout -q --detach
  wt topic
  run git config branch.topic.base
  [[ "$status" == 1 ]]
}

@test "-s adds three random characters to the directory and the branch" {
  wt -s topic
  [[ $PWD == "$main/.worktrees/topic-"??? ]]
  [[ "$(branch .)" == "${PWD##*/}" ]]
}

@test "-c copies the local settings of the current worktree, without overwriting" {
  echo main >.env
  wt parent
  echo parent >.env
  echo tools >mise.local.toml
  chmod 600 .env
  wt -c child
  [[ "$(cat .env)" == parent ]]
  [[ "$(cat mise.local.toml)" == tools ]]
  [[ $(ls -l .env) == -rw-------* ]]

  cd -- "$main"
  echo changed >.env
  wt -c child
  [[ "$(cat .env)" == parent ]]
}

@test "the local settings stay behind without -c" {
  echo main >.env
  wt topic
  [[ ! -e .env ]]
}

@test "a branch checked out elsewhere fails and leaves no directory" {
  run wt master
  [[ "$status" != 0 ]]
  [[ ! -e "$main/.worktrees/master" ]]
}

@test "outside a repository it fails and makes nothing" {
  mkdir "$tmp/plain"
  cd -- "$tmp/plain"
  export GIT_CEILING_DIRECTORIES="$tmp"
  run wt topic
  [[ "$status" != 0 ]]
  [[ ! -e .worktrees ]]
}

@test "a wrong number of names or an unknown option makes nothing" {
  run wt
  [[ "$status" != 0 ]]
  run wt one two
  [[ "$status" != 0 ]]
  run wt -x one
  [[ "$status" != 0 ]]
  [[ ! -e .worktrees ]]
}

@test "failed checkout preserves an existing empty directory" {
  mkdir -p .worktrees/master
  run wt master
  [[ "$status" != 0 ]]
  [[ -d .worktrees/master ]]
}

@test "invalid names cannot enter the main checkout or create parent directories" {
  mkdir .worktrees
  run wt ..
  [[ "$status" != 0 ]]
  run wt -s ../outside/topic
  [[ "$status" != 0 ]]
  [[ ! -e outside ]]
  run wt feat/bad..name
  [[ "$status" != 0 ]]
  [[ ! -e .worktrees/feat ]]
}

@test "a symlink cannot redirect a worktree outside the worktree directory" {
  mkdir .worktrees "$tmp/elsewhere"
  ln -s "$tmp/elsewhere" .worktrees/feat
  run wt feat/topic
  [[ "$status" != 0 ]]
  [[ ! -e "$tmp/elsewhere/topic" ]]
}
