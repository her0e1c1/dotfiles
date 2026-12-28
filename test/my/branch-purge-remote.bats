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

  export ORIGIN="$tmp/origin.git" GH_REPO=someone/else
  git init -q --bare -b master "$ORIGIN"
  git clone -q "$ORIGIN" "$tmp/main" 2>/dev/null
  cd -- "$tmp/main" || return
  git commit -q --allow-empty -m first
  old=$(git rev-parse HEAD)
  git push -q origin master HEAD:finished HEAD:reopened HEAD:stack-base HEAD:stack-top \
    HEAD:fork-name HEAD:pushed-later
  git tag finished
  git push -q origin refs/tags/finished
  git commit -q --allow-empty -m second
  git push -q origin HEAD:pushed-later

  jq -Rn --arg oid "$old" '[inputs | split(" ") | {headRepository: {nameWithOwner: .[0]},
    headRefName: .[1], headRefOid: $oid}]' >"$HOME/closed" <<'LIST'
me/app finished
me/app finished
me/app master
me/app stack-base
me/app reopened
someone/app fork-name
me/app pushed-later
LIST
  echo '[{"headRefName":"stack-top","baseRefName":"stack-base"},
         {"headRefName":"reopened","baseRefName":"master"}]' >"$HOME/open"

  export PATH="$tmp:$PATH"
  cat >"$tmp/gh" <<'SH'
#!/bin/bash
case "$*" in
"repo view $ORIGIN --json nameWithOwner,defaultBranchRef,url")
  echo '{"nameWithOwner":"me/app","defaultBranchRef":{"name":"master"},"url":"https://github.com/me/app"}' ;;
"pr list --repo https://github.com/me/app --state closed --author @me --limit 1000 --json headRefName,headRefOid,headRepository")
  cat "$HOME/closed" ;;
"pr list --repo https://github.com/me/app --state open --limit 1000 --json headRefName,baseRefName")
  cat "$HOME/open" || exit
  [[ ! -e "$HOME/next" ]] || mv "$HOME/next" "$HOME/open" ;;
*) echo "unexpected gh arguments: $*" >&2; exit 1 ;;
esac
SH
  chmod +x "$tmp/gh"
}

remote_refs() {
  git -C "$ORIGIN" for-each-ref --format='%(refname)'
}

@test "my branch purge --remote -y deletes only the matching closed head once and keeps its tag" {
  run -0 "$my" branch purge --remote -y
  [[ $(remote_refs) == "refs/heads/fork-name
refs/heads/master
refs/heads/pushed-later
refs/heads/reopened
refs/heads/stack-base
refs/heads/stack-top
refs/tags/finished" ]]
}

@test "my br purge -r lists every eligible branch and deletes them after one answer" {
  git push -q origin "$old:refs/heads/another"
  jq '.[0].headRefName = "another"' "$HOME/closed" >"$HOME/mixed"
  mv "$HOME/mixed" "$HOME/closed"
  run -0 "$my" br purge -r <<<Y
  [[ $output == *$'origin/another\norigin/finished\n2 remote branch(es) matched.'* ]]
  run -1 git -C "$ORIGIN" show-ref --verify --quiet refs/heads/another
  run -1 git -C "$ORIGIN" show-ref --verify --quiet refs/heads/finished
}

@test "my branch purge --remote asks nothing when no branch matches" {
  echo '[]' >"$HOME/closed"
  run -0 "$my" branch purge --remote </dev/null
  [[ $output == "0 remote branch(es) matched." ]]
}

@test "my branch purge --remote keeps every branch on a negative or empty answer" {
  local before
  before=$(remote_refs)
  run -0 "$my" branch purge --remote <<<n
  [[ $(remote_refs) == "$before" ]]
  run -0 "$my" branch purge --remote <<<""
  [[ $(remote_refs) == "$before" ]]
  run -0 "$my" branch purge --remote </dev/null
  [[ $(remote_refs) == "$before" ]]
}

@test "my branch purge --remote rechecks open PRs after confirmation" {
  echo '[{"headRefName":"new","baseRefName":"finished"}]' >"$HOME/next"
  run -0 "$my" branch purge --remote <<<y
  [[ $output == *"origin/finished"* ]]
  git -C "$ORIGIN" show-ref --verify --quiet refs/heads/finished
}

@test "my branch purge --remote refuses extra arguments or multiple push destinations" {
  run -2 "$my" br purge --remote -y extra
  run -2 "$my" br purge --remote -y --weeks 2
  run -2 "$my" br purge-remote -y
  git remote set-url --add --push origin "$ORIGIN"
  git remote set-url --add --push origin "$tmp/second.git"
  run -1 "$my" br purge --remote --yes
  [[ $output == *"single push URL"* ]]
  git -C "$ORIGIN" show-ref --verify --quiet refs/heads/finished
}

@test "my branch purge --remote refuses to delete on failed or incomplete PR queries" {
  local before
  before=$(remote_refs)
  mv "$HOME/open" "$HOME/hidden"
  run ! "$my" branch purge --remote --yes
  [[ $(remote_refs) == "$before" ]]
  jq -n '[range(1000) | {headRefName: "topic-\(.)", baseRefName: "master"}]' >"$HOME/open"
  run ! "$my" branch purge --remote --yes
  [[ $(remote_refs) == "$before" ]]
}

@test "my branch purge --remote fails a stale lease and preserves a concurrent push" {
  export REAL_GIT
  REAL_GIT=$(command -v git)
  cat >"$tmp/git" <<'SH'
#!/bin/bash
"$REAL_GIT" "$@" || exit
if [[ $1 == ls-remote ]]; then
  "$REAL_GIT" push -q origin HEAD:refs/heads/finished
fi
SH
  chmod +x "$tmp/git"
  run ! "$my" branch purge --remote --yes
  [[ $(git -C "$ORIGIN" rev-parse refs/heads/finished) == "$(git rev-parse HEAD)" ]]
}
