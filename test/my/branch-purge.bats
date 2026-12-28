#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export HOME="$tmp/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.com
  export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.com
  mkdir "$HOME"

  export PATH="$tmp:$PATH"
  echo '[{"headRefName":"open/tagged","baseRefName":"master"}]' >"$HOME/prs"
  cat >"$tmp/gh" <<'SH'
#!/bin/bash
[[ $* == 'pr list '*'--state open'* && -z ${GH_REPO-} ]] || exit 1
cat "$HOME/prs"
SH
  chmod +x "$tmp/gh"

  git init -q --bare -b master "$tmp/origin.git"
  git clone -q "$tmp/origin.git" "$tmp/main" 2>/dev/null
  cd -- "$tmp/main" || return
  long_ago git commit -q --allow-empty -m first
  git push -q origin master
  git remote set-head origin master
  long_ago git switch -q -c used-by-main
  long_ago git branch old/plain "$(long_ago git commit-tree -p HEAD -m unmerged 'HEAD^{tree}')"
}

add_worktrees() {
  long_ago git worktree add -q -b old/worktree "$tmp/old-worktree" 2>/dev/null
  long_ago git worktree add -q --detach "$tmp/old-detached"
  long_ago git worktree add -q -b locked "$tmp/locked"
  git worktree lock "$tmp/locked"
  long_ago git branch old/tagged
  git tag old/tagged
  long_ago git worktree add -q -b open/tagged "$tmp/open-tagged" 2>/dev/null
  git tag open/tagged
  git worktree add -q -b today "$tmp/today" 2>/dev/null
  git worktree add -q --detach "$tmp/today-detached"
  git -c core.logAllRefUpdates=false branch old/no-reflog
  long_ago git worktree add -q --detach "$tmp/runner"
  mkdir "$tmp/runner/sub"
  local dir
  for dir in old-worktree old-detached locked open-tagged today today-detached runner; do
    touch "$tmp/$dir/untracked"
  done

  abandoned="(detached)	2020-01-01	worktree: $tmp/old-detached
old/no-reflog	2020-01-01
old/plain	2020-01-01
old/tagged	2020-01-01
old/worktree	2020-01-01	worktree: $tmp/old-worktree"
}

long_ago() {
  GIT_AUTHOR_DATE=2020-01-01T00:00:00Z GIT_COMMITTER_DATE=2020-01-01T00:00:00Z "$@"
}

expect() {
  local name=$1 want=$2 got=$3
  diff -u -L "$name: expected" -L "$name: actual" <(echo "$want") <(echo "$got")
}

@test "my branch purge previews stale branches and worktrees from a linked worktree" {
  add_worktrees
  git update-ref refs/remotes/origin/stale HEAD
  cd -- "$tmp/runner/sub"
  run -0 "$my" branch purge </dev/null
  expect "preview" "$abandoned" "$(grep 2020-01-01 <<<"$output" | LC_ALL=C sort)"
  git show-ref --verify --quiet refs/heads/old/plain
  [[ -f $tmp/old-worktree/untracked && -f $tmp/old-detached/untracked ]]
  run -1 git show-ref --verify --quiet refs/remotes/origin/stale
}

@test "my branch clean is not an action and deletes nothing" {
  run ! "$my" branch clean <<<y
  run -2 "$my" branch clean -y
  run -2 "$my" branch clean --remote -y
  git show-ref --verify --quiet refs/heads/old/plain
}

@test "my branch purge fails when it cannot print the preview" {
  run -1 bash -c '"$1" branch purge 1</dev/null' _ "$my"
}

@test "my branch purge deletes the listed entries only after y" {
  add_worktrees
  cd -- "$tmp/runner/sub"
  run -0 "$my" branch purge <<<n
  [[ $output == *"Delete these? [y/N]"* ]]
  git show-ref --verify --quiet refs/heads/old/plain
  [[ -f $tmp/old-worktree/untracked ]]
  run -0 "$my" branch purge <<<y
  expect "preview" "$abandoned" "$(grep 2020-01-01 <<<"$output" | LC_ALL=C sort)"
  run -1 git show-ref --verify --quiet refs/heads/old/plain
  [[ ! -e $tmp/old-worktree && ! -e $tmp/old-detached && -f $tmp/locked/untracked ]]
}

@test "my branch purge from the main checkout also lists the other detached worktree" {
  add_worktrees
  run -0 "$my" branch purge </dev/null
  expect "preview" \
    "$(printf '%s\n%s' "$abandoned" "(detached)	2020-01-01	worktree: $tmp/runner" | LC_ALL=C sort)" \
    "$(grep 2020-01-01 <<<"$output" | LC_ALL=C sort)"
}

@test "my branch purge -y deletes only previewed entries, including untracked files" {
  add_worktrees
  cd -- "$tmp/runner/sub"
  export GH_REPO=someone/else
  run -0 "$my" branch purge -y

  expect "branches" "locked
master
open/tagged
today
used-by-main" "$(git for-each-ref --format='%(refname:lstrip=2)' refs/heads/)"
  expect "untracked files" "locked/untracked
open-tagged/untracked
runner/untracked
today-detached/untracked
today/untracked" "$(cd -- "$tmp" && find . -name untracked | sed 's|^\./||' | LC_ALL=C sort)"
  expect "tags" "old/tagged
open/tagged" "$(git tag)"
  run -0 "$my" br purge -y
  [[ $output == "No local branches or worktrees matched." ]]
}

@test "my branch purge -y keeps the current worktree reached through a symlink" {
  local head
  for head in --detach -bcurrent; do
    long_ago git worktree add -q "$head" "$tmp/link$head/wt" 2>/dev/null
    mv "$tmp/link$head" "$tmp/real$head"
    ln -s "real$head" "$tmp/link$head"
    cd -- "$tmp/link$head/wt"
    touch untracked
    run -0 "$my" branch purge -y
    [[ -f untracked ]]
    cd -- "$tmp/main"
  done
}

@test "my branch purge -y keeps a stale worktree that contains another worktree" {
  local head
  for head in --detach -bouter; do
    long_ago git worktree add -q "$head" "$tmp/$head" 2>/dev/null
    git worktree add -q -b "inner$head" "$tmp/$head/sub/inner" 2>/dev/null
    git worktree lock "$tmp/$head/sub/inner"
    touch "$tmp/$head/sub/inner/untracked"
  done
  run -0 "$my" branch purge -y
  [[ -f $tmp/--detach/sub/inner/untracked && -f $tmp/-bouter/sub/inner/untracked ]]
  git show-ref --verify --quiet refs/heads/outer
}

@test "my branch purge requires both the commit and the reflog to be old enough" {
  GIT_COMMITTER_DATE="@$(($(date +%s) - 10 * 86400)) +0000" git branch ten-days
  long_ago git branch recent-commit "$(git commit-tree -m recent 'HEAD^{tree}')"
  long_ago git worktree add -q -b current "$tmp/current"
  cd -- "$tmp/current"

  run -0 "$my" branch purge --weeks 2 --yes
  git show-ref --verify --quiet refs/heads/ten-days
  run -1 git show-ref --verify --quiet refs/heads/old/plain
  run -0 "$my" branch purge -w 1 -y
  run -1 git show-ref --verify --quiet refs/heads/ten-days
  git show-ref --verify --quiet refs/heads/recent-commit
  git show-ref --verify --quiet refs/heads/current
}

@test "my branch purge keeps an old branch checked out in a new worktree" {
  git worktree add -q "$tmp/recent" old/plain
  echo draft >"$tmp/recent/draft"

  run -0 "$my" branch purge </dev/null
  [[ $output == "0 local branch(es) or worktree(s) matched." ]]
  run -0 "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/old/plain
  [[ $(<"$tmp/recent/draft") == draft ]]
}

@test "my branch purge rejects invalid weeks and extra arguments before pruning" {
  git update-ref refs/remotes/origin/stale HEAD
  for weeks in 0 -1 01 abc 18446744073709551615; do
    run -2 "$my" branch purge -y -w "$weeks"
  done
  run -2 "$my" branch purge -y --weeks
  run -2 "$my" branch purge -y extra
  git show-ref --verify --quiet refs/remotes/origin/stale
  git show-ref --verify --quiet refs/heads/old/plain
}

@test "my branch purge refuses to delete with failed or incomplete PR results" {
  mv "$HOME/prs" "$HOME/hidden"
  run ! "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/old/plain
  jq -n '[range(1000) | {headRefName: "topic-\(.)", baseRefName: "master"}]' >"$HOME/prs"
  run ! "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/old/plain
}

@test "my branch purge keeps a stale branch that an open PR merges into" {
  long_ago git branch stack-base old/plain
  echo '[{"headRefName":"stack-top","baseRefName":"stack-base"}]' >"$HOME/prs"
  run -0 "$my" branch purge </dev/null
  [[ $output == *old/plain* && $output != *stack-base* ]]
  run -0 "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/stack-base
  run -1 git show-ref --verify --quiet refs/heads/old/plain
}

@test "my branch purge refuses to delete without a successful fetch" {
  git remote set-url origin "$tmp/missing.git"
  run ! "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/old/plain
}

@test "my branch purge follows a renamed default branch of origin" {
  git config remote.origin.followRemoteHEAD never
  git push -q origin master:trunk
  long_ago git branch trunk old/plain
  git -C "$tmp/origin.git" symbolic-ref HEAD refs/heads/trunk

  run -0 "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/trunk
  run -1 git show-ref --verify --quiet refs/heads/old/plain
  [[ $(git symbolic-ref refs/remotes/origin/HEAD) == refs/remotes/origin/trunk ]]
}

@test "my branch purge refuses to delete when origin's HEAD matches no branch" {
  local orphan
  orphan=$(git -C "$tmp/origin.git" commit-tree -m orphan 'HEAD^{tree}')
  git -C "$tmp/origin.git" update-ref --no-deref HEAD "$orphan"
  run -1 "$my" branch purge -y
  git show-ref --verify --quiet refs/heads/old/plain
}
