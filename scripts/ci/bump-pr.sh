#!/usr/bin/env bash

# Commit the changes to one file on an update branch, then open or update a pull request. With
# --auto-merge, the pull request merges automatically. Does nothing when the file is unchanged.
#
# Usage: bump-pr.sh [--auto-merge] BRANCH TITLE BODY FILE

set -euo pipefail

auto_merge=false
if [[ $1 == --auto-merge ]]; then
  auto_merge=true
  shift
fi
branch=$1 title=$2 body=$3 file=$4

if git diff --quiet -- "$file"; then
  exit 0
fi
git config user.name 'github-actions[bot]'
git config user.email '41898282+github-actions[bot]@users.noreply.github.com'
git switch --create "$branch"
git commit --message "$title" -- "$file"
git push --force origin "$branch"
pr=$(gh pr list --head "$branch" --json url --jq '.[0].url')
if [[ -z $pr ]]; then
  pr=$(gh pr create --head "$branch" --title "$title" --body "$body")
  # Runs for a pull request that GITHUB_TOKEN opened wait for approval. A push with the
  # deploy key starts the required checks without it.
  git commit --allow-empty --message 'Start the required checks'
  git push origin "$branch"
else
  # The body can name the new version, such as in a compare link, so refresh it.
  gh pr edit "$pr" --body "$body"
fi
if [[ $auto_merge == true ]]; then
  # GitHub merges the PR only after the checks required on master have passed.
  gh pr merge --auto --squash "$pr"
fi
