#!/usr/bin/env bash
set -euo pipefail

# A README covers install, tasks, and layout or usage only. Details belong in .env.example,
# task descriptions, or docs/, so a long README fails the check. The check counts words,
# because a line limit still lets table rows and paragraphs grow.
cd "$(git rev-parse --show-toplevel)"

status=0
while IFS= read -r -d '' file; do
  [[ -f $file ]] || continue
  case $file in
  # These two were already longer than the default. Lower the limit when you shorten one.
  gcp/README.md) max=1850 ;;
  my/README.md) max=650 ;;
  *) max=450 ;;
  esac
  words=$(($(wc -w <"$file")))
  if ((words > max)); then
    echo "$file has $words words, over $max. Cut it, or move details to .env.example, a task description, or docs/." >&2
    status=1
  fi
done < <(git ls-files -z -- '*README.md')
exit "$status"
