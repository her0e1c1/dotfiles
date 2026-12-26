#!/usr/bin/env bash

set -euo pipefail

branch=$1 title=$2 body=$3
shift 3

if git diff --quiet -- "$@"; then
  exit 0
fi
git config user.name 'github-actions[bot]'
git config user.email '41898282+github-actions[bot]@users.noreply.github.com'
git switch --create "$branch"
git commit --message "$title" -- "$@"
pr=$(gh pr list --head "$branch" --json url --jq '.[0].url')
if [[ -n ${NO_AUTO_MERGE:-} ]]; then
  body+=$'\n\nReview the diff, then merge this pull request by hand.'
  if [[ -n $pr ]]; then
    auto_merge=$(gh pr view "$pr" --json autoMergeRequest --jq '.autoMergeRequest != null')
    if [[ $auto_merge == true ]]; then
      gh pr merge --disable-auto "$pr"
    fi
  fi
else
  body+=$'\n\nGitHub merges this pull request after the required checks pass.'
fi
git push --force origin "$branch"
if [[ -n $pr ]]; then
  gh pr edit "$pr" --body "$body"
else
  pr=$(gh pr create --head "$branch" --title "$title" --body "$body")
  git commit --allow-empty --message 'Start the required checks'
  git push origin "$branch"
fi
if [[ -n ${NO_AUTO_MERGE:-} ]]; then
  exit 0
fi
gh pr merge --auto --squash "$pr"
