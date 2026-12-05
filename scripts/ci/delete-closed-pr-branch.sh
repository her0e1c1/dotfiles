#!/usr/bin/env bash

set -euo pipefail

if [[ ! "${1:-}" =~ ^[1-9][0-9]*$ || $# -gt 2 || ($# -eq 2 && "$2" != --apply) ]]; then
  echo 'Usage: mise run delete-closed-pr-branch <PR番号> [--apply]' >&2
  exit 2
fi

repo=her0e1c1/dotfiles
api() { gh api --hostname github.com "$@"; }
count_open() { gh pr list --repo "$repo" --state open "$@" --json number --jq length; }
remote_git() { git -c credential.helper= -c 'credential.helper=!gh auth git-credential' "$@"; }

pr=$(api "repos/$repo/pulls/$1" --jq '[.state, .merged, .head.repo.full_name, .head.ref, .head.sha] | @tsv')
IFS=$'\t' read -r state merged head_repo branch head_sha <<<"$pr"
if [[ "$state" != closed || "$merged" != false || "$head_repo" != "$repo" || "$branch" == master || "$branch" == main || "$branch" == develop ]]; then
  echo 'この PR の作業ブランチは削除対象外です。'
  exit 0
fi

head_count=$(count_open --head "$branch")
base_count=$(count_open --base "$branch")
if [[ "$head_count" != 0 || "$base_count" != 0 ]]; then
  echo '別のオープン PR がこのブランチを使用しています。'
  exit 0
fi

current_sha=$(remote_git ls-remote --refs "https://github.com/$repo.git" "refs/heads/$branch" | cut -f1)
if [[ -z "$current_sha" ]]; then
  echo 'ブランチは削除済みです。'
  exit 0
fi
if [[ "$current_sha" != "$head_sha" ]]; then
  echo 'ブランチは更新済みです。'
  exit 0
fi

if [[ "${2:-}" == --apply ]]; then
  # Reject deletion if a push updated the branch after the preceding check.
  remote_git push \
    --force-with-lease="refs/heads/$branch:$head_sha" "https://github.com/$repo.git" ":refs/heads/$branch"
  printf '削除しました: %s\n' "$branch"
else
  printf '削除候補: %s\n' "$branch"
fi
