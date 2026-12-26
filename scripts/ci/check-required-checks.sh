#!/usr/bin/env bash

set -euo pipefail

list="$(dirname -- "${BASH_SOURCE[0]}")/required-checks.json"
# Assign both before comparing, so a failed request or an unreadable list fails the script.
declared=$(jq -r '.[].context' "$list" | sort)
live=$(gh api 'repos/{owner}/{repo}/rules/branches/master' |
  jq -r '.[] | select(.type == "required_status_checks").parameters.required_status_checks[].context' |
  sort -u)

if ! diff -u --label scripts/ci/required-checks.json --label 'required on GitHub' \
  <(echo "$declared") <(echo "$live"); then
  echo 'error: the required checks differ. A repository admin applies the list with: mise run ci-setup' >&2
  exit 1
fi
echo "required checks match: ${declared//$'\n'/, }"
