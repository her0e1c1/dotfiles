#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

status=0
while IFS= read -r -d '' file; do
  [[ -f $file ]] || continue
  if [[ ${file##*/} == AGENTS.md ]]; then
    max=1000
    unit=characters
    count=$(LC_ALL=C.UTF-8 wc -m <"$file")
  else
    case $file in
    README.md | config/keyboard/README.md | docs/cheatsheets/README.md) max=250 ;;
    docs/cheatsheets/*.md | .claude/skills/*.md) max=3500 ;;
    home/.agents/skills/*.md) max=500 ;;
    *) max= ;;
    esac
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
