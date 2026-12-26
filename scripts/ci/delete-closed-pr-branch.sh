#!/usr/bin/env bash

set -euo pipefail

if [[ $# -gt 1 || ($# -eq 1 && "$1" != --apply) ]]; then
  echo 'Usage: mise run delete-closed-pr-branch [--apply]' >&2
  exit 2
fi

repo=her0e1c1/dotfiles
remote_git() { git -c credential.helper= -c 'credential.helper=!gh auth git-credential' "$@"; }

in_use=$(gh pr list --repo "$repo" --state open --limit 1000 --json headRefName,baseRefName \
  --jq '.[] | .headRefName, .baseRefName')
remote=$(remote_git ls-remote --refs "https://github.com/$repo.git" 'refs/heads/*')
closed=$(gh pr list --repo "$repo" --state closed --search is:unmerged --limit 1000 \
  --json number,headRefName,headRefOid,isCrossRepository \
  --jq '.[] | select(.isCrossRepository | not) | [.number, .headRefName, .headRefOid] | @tsv')

found=0
while IFS=$'\t' read -r number branch head_sha; do
  [[ -n $branch && $branch != master && $branch != main && $branch != develop ]] || continue
  grep -Fxq -- "$branch" <<<"$in_use" && continue
  grep -Fxq -- "$head_sha	refs/heads/$branch" <<<"$remote" || continue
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
