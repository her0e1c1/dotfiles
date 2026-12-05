#!/usr/bin/env bash

# Commit the changes to the given files on an update branch, then open or update a pull request that
# merges automatically. Does nothing when the files are unchanged.
#
# Usage: bump-pr.sh BRANCH TITLE BODY FILE...

set -euo pipefail

branch=$1 title=$2 body=$3
shift 3
files=("$@")

if git diff --quiet -- "${files[@]}"; then
  exit 0
fi
git config user.name 'github-actions[bot]'
git config user.email '41898282+github-actions[bot]@users.noreply.github.com'
git switch --create "$branch"
git commit --message "$title" -- "${files[@]}"
git push --force origin "$branch"
pr=$(gh pr list --head "$branch" --json url --jq '.[0].url')
if [[ -z $pr ]]; then
  pr=$(gh pr create --head "$branch" --title "$title" --body "$body")
  # Runs for a pull request that GITHUB_TOKEN opened wait for approval. A push with the
  # deploy key starts the required checks without it.
  git commit --allow-empty --message 'Start the required checks'
  git push origin "$branch"
fi
# GitHub merges the PR only after the checks required on master have passed.
gh pr merge --auto --squash "$pr"
