#!/usr/bin/env bash

set -euo pipefail

if [[ $# -gt 1 || ($# -eq 1 && "$1" != --apply) ]]; then
  echo 'Usage: mise run delete-closed-pr-branch [--apply]' >&2
  exit 2
fi

repo=her0e1c1/dotfiles
remote_git() { git -c credential.helper= -c 'credential.helper=!gh auth git-credential' "$@"; }

replayed_on_master() {
  local tip=$1 parent=$2 merged=$3 master=$4 trees history
  [[ -n $master && -n $merged ]] || return 1
  [[ $(git show -s --no-show-signature --format=%P "$tip" --) == "$parent" ]] || return 1
  git merge-base --is-ancestor "$merged" "$master" || return 1
  trees=$(git log -2 --no-show-signature --format=%T "$tip" --) || return 1
  history=$(git log --first-parent --no-show-signature --format=%T "$merged^..$master" --) || return 1
  [[ $trees == *$'\n'* && $history == *"$trees"* ]]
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
in_use=$(gh pr list --repo "$repo" --state open --limit 1000 --json headRefName,baseRefName \
  --jq 'if length >= 1000 then error("Reached the 1,000 open PR limit") else .[] | .headRefName, .baseRefName end')
remote=$(remote_git ls-remote --refs "https://github.com/$repo.git" 'refs/heads/*')
master=$(awk '$2 == "refs/heads/master" {print $1}' <<<"$remote")

found=0
while IFS=$'\t' read -r number branch head_sha parent merged; do
  [[ -n $branch && $branch != master && $branch != main && $branch != develop ]] || continue
  grep -Fxq -- "$head_sha	refs/heads/$branch" <<<"$remote" || continue
  grep -Fxq -- "$branch" <<<"$in_use" && continue
  [[ -z $parent ]] || replayed_on_master "$head_sha" "$parent" "$merged" "$master" || continue
  found=1
  if [[ "${1:-}" == --apply ]]; then
    remote_git push \
      --force-with-lease="refs/heads/$branch:$head_sha" "https://github.com/$repo.git" ":refs/heads/$branch"
    printf '削除しました: %s (#%s)\n' "$branch" "$number"
  else
    printf '削除候補: %s (#%s)\n' "$branch" "$number"
  fi
done <<<"$closed"

if [[ "$found" == 0 ]]; then
  echo '削除対象のブランチはありません。'
fi
