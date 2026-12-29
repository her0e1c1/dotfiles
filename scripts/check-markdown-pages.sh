#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

word_limits=(
  "README.md 250"
  "config/keyboard/README.md 250"
  "docs/cheatsheets/README.md 250"
  "docs/cheatsheets/*.md 3500"
  ".claude/skills/*.md 3500"
  "home/.agents/skills/*.md 500"
)

status=0
while IFS= read -r -d '' file; do
  [[ -f $file ]] || continue
  if [[ ${file##*/} == AGENTS.md ]]; then
    max=1000
    unit=characters
    count=$(LC_ALL=C.UTF-8 wc -m <"$file")
  else
    max=
    for rule in "${word_limits[@]}"; do
      read -r pattern limit <<<"$rule"
      # shellcheck disable=SC2053
      if [[ $file == $pattern ]]; then
        max=$limit
        break
      fi
    done
    unit=words
    count=$(wc -w <"$file")
  fi
  if [[ -z $max ]]; then
    echo "$file is a new Markdown page. Delete it, and explain behavior in a task description or --help." >&2
    status=1
  elif ((count > max)); then
    echo "$file has $((count)) $unit, over $max. Cut it, and explain behavior in a task description or --help." >&2
    status=1
  fi
done < <(git ls-files -z -- '*.md')
exit "$status"
