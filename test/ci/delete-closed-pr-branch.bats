#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  cleanup="$BATS_TEST_DIRNAME/../../scripts/ci/delete-closed-pr-branch.sh"
  cd -- "$BATS_TEST_TMPDIR" || return
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 GIT_ALLOW_PROTOCOL=file
  git init -q -b master
  git config user.name test
  git config user.email test@example.com
  git commit -q --allow-empty -m first
  for branch in dependabot/update unmerged moved fork open base; do
    git branch "$branch"
  done
  git switch -q moved
  git commit -q --allow-empty -m later
  git switch -q master
  git clone -q --bare . origin.git
  git config url."$PWD/origin.git".insteadOf https://github.com/her0e1c1/dotfiles.git

  jq -Rn --arg oid "$(git rev-parse HEAD)" '[inputs | split(" ") |
    {number: .[0], headRefName: .[1], headRefOid: $oid, state: .[2], isCrossRepository: (.[1] == "fork")}]' >closed.json <<'PRS'
8 dependabot/update MERGED
7 unmerged CLOSED
6 moved MERGED
5 fork MERGED
4 open MERGED
3 base MERGED
2 master MERGED
1 dependabot/update MERGED
PRS
  echo '[{"headRefName":"open","baseRefName":"base"}]' >open.json
  mkdir activity
  export PATH="$PWD:$PATH"
  cat >gh <<'SH'
#!/usr/bin/env bash
set -eu
case " $* " in
  *' api repos/her0e1c1/dotfiles/branches?'*)
    git -C origin.git for-each-ref --format='%(refname:lstrip=2) %(objectname)' refs/heads |
      jq -Rn '[inputs | split(" ") | {name: .[0], commit: {sha: .[1]}, protected: (.[0] == "protected")}]' |
      jq -r "${!#}" ;;
  *' api repos/her0e1c1/dotfiles/activity '*)
    for arg in "$@"; do
      if [[ $arg == ref=refs/heads/* ]]; then
        path="activity/${arg#ref=refs/heads/}"
        if [[ -f $path ]]; then cat "$path"; else echo '[]'; fi
        exit 0
      fi
    done
    exit 2 ;;
  *' api repos/her0e1c1/dotfiles '*) echo default-branch ;;
  *' --author '*) exit 1 ;;
  *' --state open '*)
    echo >>open-calls
    if [[ $(wc -l <open-calls) -gt 1 && -f later-open.json ]]; then
      jq -r "${!#}" later-open.json
    else
      jq -r "${!#}" open.json
    fi ;;
  *' --state closed '*)
    if [[ $* == *'is:unmerged'* ]]; then
      jq 'map(select(.state == "CLOSED"))' closed.json | jq -r "${!#}"
    else
      jq -r "${!#}" closed.json
    fi ;;
  *) exit 1 ;;
esac
SH
  chmod +x gh
}

remote_refs() {
  git -C origin.git for-each-ref --format='%(refname:short) %(objectname)' refs/heads
}

last_push() {
  local branch=$1 days=$2 sha
  sha=$(git -C origin.git rev-parse "refs/heads/$branch")
  mkdir -p "$(dirname "activity/$branch")"
  jq -n --arg ref "refs/heads/$branch" --arg after "$sha" --argjson days "$days" \
    '[{$ref, $after, timestamp: (now - $days * 86400 | todate)}]' >"activity/$branch"
}

@test "preview lists merged and unmerged PR branches once without deleting them" {
  local before
  before=$(remote_refs)
  run -0 "$cleanup"
  [[ ${#lines[@]} == 2 ]]
  [[ $output == *"dependabot/update"* && $output == *"unmerged"* ]]
  [[ $(remote_refs) == "$before" ]]
}

@test "apply keeps changed branches, fork names, open PR heads and bases, and master" {
  local kept
  kept=$(remote_refs | grep -Ev '^(dependabot/update|unmerged) ')
  run -0 "$cleanup" --apply
  [[ $(remote_refs) == "$kept" ]]
}

@test "apply deletes each branch once and goes on to the next candidate" {
  run -0 "$cleanup" --apply
  [[ $(grep -c '^削除しました: dependabot/update ' <<<"$output") == 1 ]]
  [[ $(grep -c '^削除しました: unmerged ' <<<"$output") == 1 ]]
  [[ $(grep -c '^削除しました: ' <<<"$output") == 2 ]]
}

@test "apply keeps a branch that an open PR started using after the first list" {
  echo '[{"headRefName":"another","baseRefName":"dependabot/update"}]' >later-open.json
  git push -q origin.git HEAD:claude/idle
  last_push claude/idle 30
  echo '[{"headRefName":"claude/idle","baseRefName":"master"}]' >idle-open.json
  jq -s add later-open.json idle-open.json >both.json
  mv both.json later-open.json
  run -0 "$cleanup" --apply
  [[ $output == *"削除を見送りました: dependabot/update (開いている PR が使用中)"* ]]
  [[ $output == *"削除を見送りました: claude/idle (開いている PR が使用中)"* ]]
  git -C origin.git show-ref --verify --quiet refs/heads/dependabot/update
  git -C origin.git show-ref --verify --quiet refs/heads/claude/idle
  run -1 git -C origin.git show-ref --verify --quiet refs/heads/unmerged
}

@test "apply skips a deletion and fails when the open PRs cannot be checked again" {
  echo 'not json' >later-open.json
  run -1 "$cleanup" --apply
  [[ $output == *"削除を見送りました: dependabot/update (開いている PR を再確認できません)"* ]]
  [[ $output == *"削除を見送りました: unmerged (開いている PR を再確認できません)"* ]]
  git -C origin.git show-ref --verify --quiet refs/heads/dependabot/update
  git -C origin.git show-ref --verify --quiet refs/heads/unmerged
}

@test "apply stops before deleting any branch when the open PR list reaches its limit" {
  local before
  before=$(remote_refs)
  jq -n '[range(1000) | {headRefName: "topic-\(.)", baseRefName: "master"}]' >open.json
  run ! "$cleanup" --apply
  [[ $output == *"open PR limit"* ]]
  [[ $(remote_refs) == "$before" ]]
}

stacked_prs() {
  local parent tip
  git switch -q -c stacked
  git commit -q --allow-empty -m "original PR head"
  parent=$(git rev-parse HEAD)
  echo followup >file
  git add file
  git commit -q -m "merge into stacked"
  tip=$(git rev-parse HEAD)
  git switch -q master
  git commit -q --allow-empty -m "original PR on master"
  git push -q origin.git master stacked
  jq -n --arg parent "$parent" --arg tip "$tip" --arg merged "$(git rev-parse HEAD)" '[
    {number: 503, state: "MERGED", isCrossRepository: false, headRefName: "stacked", headRefOid: $parent,
      baseRefName: "master", mergeCommit: {oid: $merged}},
    {number: 504, state: "MERGED", isCrossRepository: false, headRefName: "child", headRefOid: "other",
      baseRefName: "stacked", baseRefOid: $parent, mergeCommit: {oid: $tip}}
  ]' >closed.json
}

replay_on_master() {
  git restore --source=stacked --staged --worktree file
  git commit -q -m "replay on master"
  echo later >file
  git commit -qam "advance master"
  git push -q origin.git master
}

@test "a stacked PR base becomes eligible when master repeats the same change under another SHA" {
  stacked_prs
  run -0 "$cleanup" --apply
  git -C origin.git show-ref --verify --quiet refs/heads/stacked
  replay_on_master
  run -0 "$cleanup"
  [[ $output == *"stacked"* ]]
  git -C origin.git show-ref --verify --quiet refs/heads/stacked
  run -0 "$cleanup" --apply
  run -1 git -C origin.git show-ref --verify --quiet refs/heads/stacked
}

@test "an identical final tree on master is insufficient when the starting trees differ" {
  stacked_prs
  echo different >file
  git add file
  git commit -q -m "unrelated starting point"
  replay_on_master
  run -0 "$cleanup" --apply
  git -C origin.git show-ref --verify --quiet refs/heads/stacked
}

@test "a change reverted before the original PR merged does not count as a replay" {
  echo followup >file
  git add file
  git commit -q -m "old change"
  git revert --no-edit HEAD
  stacked_prs
  run -0 "$cleanup" --apply
  git -C origin.git show-ref --verify --quiet refs/heads/stacked
}

@test "matching trees require two related merges in the same repository" {
  stacked_prs
  replay_on_master
  cp closed.json both.json
  for change in '.[0].state = "CLOSED"' '.[1].isCrossRepository = true' '.[1].baseRefOid = "different"'; do
    jq "$change" both.json >closed.json
    run -0 "$cleanup" --apply
    git -C origin.git show-ref --verify --quiet refs/heads/stacked
  done
}

@test "a stacked PR base stays protected while in use or after a new push" {
  stacked_prs
  replay_on_master
  echo '[{"headRefName":"another","baseRefName":"stacked"}]' >open.json
  run -0 "$cleanup" --apply
  git -C origin.git show-ref --verify --quiet refs/heads/stacked
  echo '[]' >open.json
  git switch -q stacked
  git commit -q --allow-empty -m "new work"
  git push -q origin.git stacked
  run -0 "$cleanup" --apply
  [[ $(git -C origin.git rev-parse stacked) == "$(git rev-parse stacked)" ]]
}

@test "14 days since the last push qualifies both a moved branch and one without a PR" {
  git push -q origin.git HEAD:claude/unused
  last_push claude/unused 14
  last_push moved 21
  run -0 "$cleanup"
  [[ $output == *"claude/unused"* && $output == *"moved"* ]]
  git -C origin.git show-ref --verify --quiet refs/heads/claude/unused
  run -0 "$cleanup" --apply
  run -1 git -C origin.git show-ref --verify --quiet refs/heads/claude/unused
  run -1 git -C origin.git show-ref --verify --quiet refs/heads/moved
}

@test "a recent push, missing history or activity for another tip keeps a branch" {
  git push -q origin.git HEAD:recent HEAD:unknown HEAD:stale-data
  last_push recent 13
  last_push stale-data 20
  git push -q origin.git moved:stale-data
  run -0 "$cleanup" --apply
  for name in recent unknown stale-data; do
    git -C origin.git show-ref --verify --quiet "refs/heads/$name"
  done
}

@test "a closed PR for 01 does not make a new branch named 1 eligible at the same commit" {
  git push -q origin.git HEAD:refs/heads/01 HEAD:refs/heads/1
  jq '[.[0] | .headRefName = "01"]' closed.json >numeric.json
  mv numeric.json closed.json
  last_push 1 0
  run -0 "$cleanup" --apply
  git -C origin.git show-ref --verify --quiet refs/heads/1
  run -1 git -C origin.git show-ref --verify --quiet refs/heads/01
}

@test "age never overrides the default branch, branch protection or either end of an open PR" {
  git push -q origin.git HEAD:default-branch HEAD:protected
  for name in default-branch protected master open base; do
    last_push "$name" 30
  done
  run -0 "$cleanup" --apply
  for name in default-branch protected master open base; do
    git -C origin.git show-ref --verify --quiet "refs/heads/$name"
  done
}
