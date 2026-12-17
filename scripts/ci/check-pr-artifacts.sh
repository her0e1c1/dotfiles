#!/usr/bin/env bash

set -euo pipefail

if [[ $# != 1 || ! $1 =~ ^[1-9][0-9]*$ ]]; then
  echo 'Usage: scripts/ci/check-pr-artifacts.sh <PR number>' >&2
  exit 2
fi

repo=${GITHUB_REPOSITORY:-$(gh repo view --json nameWithOwner --jq .nameWithOwner)}
# Attaching an artifact starts no workflow, so wait for the author to attach them after a push.
timeout=${PR_ARTIFACTS_TIMEOUT_SECONDS:-600}
deadline=$((SECONDS + timeout))

# The artifacts that AGENTS.md requires, and the patterns each body must match. Every one must be
# an HTML page with its own styling. The newest version of each name is checked. A figure is an
# image, an inline SVG, or a Mermaid block; Background may be prose alone.
# shellcheck disable=SC2016 # $ starts jq variables, not shell expansions.
failures='
"<img|<svg|class=\"mermaid\"" as $figure
| [
  {name: "Background", patterns: ["<style"]},
  {name: "Overview", patterns: ["<style", $figure]},
  {name: "Before and after", patterns: ["<style", $figure]},
  {name: "Verification", patterns: ["<style"]}
] as $required
| INDEX(group_by(.name)[] | max_by(.updated_at); .name) as $latest
| $required[]
| .name as $name
| $latest[$name] as $artifact
| if $artifact == null then "\($name): missing"
  elif $artifact.type != "embedded_html" then "\($name): type is \($artifact.type), not embedded_html"
  else .patterns[] as $pattern | select($artifact.body // "" | test($pattern; "i") | not)
    | "\($name): body has no \($pattern)"
  end
'

while :; do
  # --paginate prints one array per page, so -s joins them before grouping by name.
  found=$(gh api --paginate -H 'X-GitHub-Api-Version: 2026-03-10' \
    "repos/$repo/pulls/$1/artifacts?commit_oid=all&per_page=100" | jq -rs "add // [] | $failures")
  if [[ -z $found ]]; then
    echo "PR #$1: Background, Overview, Before and after, and Verification artifacts attached"
    exit 0
  fi
  if ((SECONDS >= deadline)); then
    printf 'PR #%s: artifacts still failing after %ss:\n%s\n' "$1" "$timeout" "$found" >&2
    echo 'Attach them as AGENTS.md describes, then rerun this job.' >&2
    exit 1
  fi
  count=$(wc -l <<<"$found")
  echo "PR #$1: $((count)) artifact checks failing, retrying in 30s"
  sleep 30
done
