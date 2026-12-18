#!/usr/bin/env bash

# Commit the changes under the given paths, new and deleted files included, on an update branch,
# then open or update a pull request that merges automatically. Does nothing when nothing changed.
# Set NO_AUTO_MERGE to a non-empty value to leave the pull request for a person to review and merge.
#
# Usage: bump-pr.sh BRANCH TITLE BODY PATH...

set -euo pipefail

branch=$1 title=$2 body=$3
shift 3

git add --all -- "$@"
if git diff --cached --quiet; then
  exit 0
fi
git config user.name 'github-actions[bot]'
git config user.email '41898282+github-actions[bot]@users.noreply.github.com'
git switch --create "$branch"
git commit --message "$title"
git push --force origin "$branch"
pr=$(gh pr list --head "$branch" --json url --jq '.[0].url')
if [[ -z $pr ]]; then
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
