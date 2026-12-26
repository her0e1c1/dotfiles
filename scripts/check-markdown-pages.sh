#!/usr/bin/env bash
set -euo pipefail

# Task descriptions, usage, --help and command messages explain behavior. A Markdown page that no
# rule allows, or one over its word limit, fails this check, so that explanation does not pile up.
cd "$(git rev-parse --show-toplevel)"

# "<path pattern> <max words>". The first match applies, and * also matches /.
rules=(
  "README.md 250"
  "config/keyboard/README.md 250"
  "docs/cheatsheets/README.md 250"
  "docs/cheatsheets/*.md 3500"
  # Instructions for agents.
  "AGENTS.md 650"
  "*/AGENTS.md 400"
  ".claude/skills/*.md 3500"
  "home/.agents/skills/*.md 500"
)

status=0
while IFS= read -r -d '' file; do
  [[ -f $file ]] || continue
  max=
  for rule in "${rules[@]}"; do
    read -r pattern limit <<<"$rule"
    # The unquoted right side matches as a pattern.
    # shellcheck disable=SC2053
    if [[ $file == $pattern ]]; then
      max=$limit
      break
    fi
  done
  words=$(($(wc -w <"$file")))
  if [[ -z $max ]]; then
    echo "$file is a new Markdown page. Delete it, and explain behavior in a task description or --help." >&2
    status=1
  elif ((words > max)); then
    echo "$file has $words words, over $max. Cut it, and explain behavior in a task description or --help." >&2
    status=1
  fi
done < <(git ls-files -z -- '*.md')
exit "$status"
