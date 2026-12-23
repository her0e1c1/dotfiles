#!/usr/bin/env bash

# Commit the changes to the given files on an update branch, then open or update a pull request that
# merges automatically. Does nothing when the files are unchanged.
# Set NO_AUTO_MERGE to a non-empty value to leave the pull request for a person to review and merge.
#
# Usage: bump-pr.sh BRANCH TITLE BODY FILE...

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
  # An earlier run can have turned auto-merge on. Turn it off before the push, so GitHub cannot
  # merge the new commit.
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
  # Runs for a pull request that GITHUB_TOKEN opened wait for approval. A push with the
  # deploy key starts the required checks without it.
  git commit --allow-empty --message 'Start the required checks'
  git push origin "$branch"
fi
if [[ -n ${NO_AUTO_MERGE:-} ]]; then
  exit 0
fi
# GitHub merges the PR only after the checks required on master have passed.
gh pr merge --auto --squash "$pr"
