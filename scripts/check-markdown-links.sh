#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
git ls-files -z -- '*.md' |
  while IFS= read -r -d '' file; do
    [[ -f "$file" && ! -L "$file" ]] || continue
    file=${file//\[/[[]}
    file=${file//\*/[*]}
    file=${file//\?/[?]}
    printf './%s\0' "$file"
  done |
  xargs -0 -r lychee --offline --no-progress \
    --include-verbatim=false --include-fragments=anchor-only --
