#!/usr/bin/env bash
set -euo pipefail

# A README holds install commands and links. Behavior is explained by task descriptions and
# --help, so a long README fails the check. The check counts words,
# because a line limit still lets table rows and paragraphs grow.
cd "$(git rev-parse --show-toplevel)"
max=250

status=0
while IFS= read -r -d '' file; do
  [[ -f $file ]] || continue
  words=$(($(wc -w <"$file")))
  if ((words > max)); then
    echo "$file has $words words, over $max. Cut it, and explain behavior in a task description or --help." >&2
    status=1
  fi
done < <(git ls-files -z -- '*README.md')
exit "$status"
