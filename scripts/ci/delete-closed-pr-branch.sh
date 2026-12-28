#!/usr/bin/env bash

set -euo pipefail

if [[ $# -gt 1 || ($# -eq 1 && "$1" != --apply) ]]; then
  echo 'Usage: mise run delete-closed-pr-branch [--apply]' >&2
  exit 2
fi

repo=her0e1c1/dotfiles

replayed_on_master() {
  local tip=$1 parent=$2 merged=$3 master=$4 trees history
  [[ -n $master && -n $merged ]] || return 1
  [[ $(git show -s --no-show-signature --format=%P "$tip" --) == "$parent" ]] || return 1
  git merge-base --is-ancestor "$merged" "$master" || return 1
  trees=$(git log -2 --no-show-signature --format=%T "$tip" --) || return 1
  history=$(git log --first-parent --no-show-signature --format=%T "$merged^..$master" --) || return 1
  [[ $trees == *$'\n'* && $history == *"$trees"* ]]
}

inactive_since() {
  gh api "repos/$repo/activity" --method GET -f "ref=refs/heads/$1" -f direction=desc -F per_page=1 |
    jq -r --arg ref "refs/heads/$1" --arg sha "$2" '
      .[0] | select(.ref == $ref and .after == $sha)
      | .timestamp | select(fromdateiso8601 <= now - 14 * 86400)'
}

# shellcheck disable=SC2016
closed=$(gh pr list --repo "$repo" --state closed --limit 1000 \
  --json number,headRefName,headRefOid,isCrossRepository,state,baseRefName,baseRefOid,mergeCommit \
  --jq 'map(select(.isCrossRepository == false)) as $prs
    | ($prs | map(select(.state == "MERGED"))) as $merged
    | [($prs[] | [.number, .headRefName, .headRefOid]),
       ($merged[] | select(.baseRefName != "master" and .baseRefOid and .mergeCommit.oid) as $child
        | $merged[] | select(.baseRefName == "master" and .headRefName == $child.baseRefName
            and .headRefOid == $child.baseRefOid)
        | [.number, .headRefName, $child.mergeCommit.oid, .headRefOid, .mergeCommit.oid])]
    | unique_by(.[1:3])[] | @tsv')
open_pr_refs() {
  gh pr list --repo "$repo" --state open --limit 1000 --json headRefName,baseRefName \
    --jq 'if length >= 1000 then error("Reached the 1,000 open PR limit") else .[] | .headRefName, .baseRefName end'
}

in_use=$(open_pr_refs)
default=$(gh api "repos/$repo" --jq '.default_branch // error("Missing default branch")')
remote=$(gh api "repos/$repo/branches?per_page=100" --paginate --jq '.[] | [.name, .commit.sha, .protected] | @tsv')
master=$(awk '$1 == "master" {print $2}' <<<"$remote")

found=0
skipped=0
while IFS=$'\t' read -r branch head_sha protected; do
  [[ $protected == false && $branch != "$default" && $branch != master && $branch != main && $branch != develop ]] || continue
  grep -Fxq -- "$branch" <<<"$in_use" && continue
  match=$(awk -v key="$branch:$head_sha" '$2 ":" $3 == key {print $1, $4, $5; exit}' <<<"$closed")
  read -r number parent merged <<<"$match"
  if [[ -n $number ]] && { [[ -z $parent ]] || replayed_on_master "$head_sha" "$parent" "$merged" "$master"; }; then
    reason="#$number"
  else
    updated=$(inactive_since "$branch" "$head_sha")
    [[ -n $updated ]] || continue
    reason="最終更新 $updated"
  fi
  found=1
  if [[ "${1:-}" == --apply ]]; then
    if ! in_use_now=$(open_pr_refs); then
      printf '削除を見送りました: %s (開いている PR を再確認できません)\n' "$branch" >&2
      skipped=1
      continue
    fi
    if grep -Fxq -- "$branch" <<<"$in_use_now"; then
      printf '削除を見送りました: %s (開いている PR が使用中)\n' "$branch"
      continue
    fi
    git -c credential.helper= -c 'credential.helper=!gh auth git-credential' push \
      --force-with-lease="refs/heads/$branch:$head_sha" "https://github.com/$repo.git" ":refs/heads/$branch"
    printf '削除しました: %s (%s)\n' "$branch" "$reason"
  else
    printf '削除候補: %s (%s)\n' "$branch" "$reason"
  fi
done <<<"$remote"

if [[ "$found" == 0 ]]; then
  echo '削除対象のブランチはありません。'
fi

exit "$skipped"
