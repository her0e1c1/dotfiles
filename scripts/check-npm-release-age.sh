#!/usr/bin/env bash
set -euo pipefail

root=$(git rev-parse --show-toplevel)
cd "$root"
git ls-files -z -- ':(glob)**/package.json' | (
  status=0
  while IFS= read -r -d '' file; do
    dir=$(dirname -- "$file")
    if ! grep -qxF -e 'min-release-age=7' -- "$dir/.npmrc" 2>/dev/null; then
      echo "$dir/.npmrc is missing min-release-age=7" >&2
      status=1
    fi
  done
  exit "$status"
)
