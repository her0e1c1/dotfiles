#!/usr/bin/env bash
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
# mise writes its own package.json under home/.config/mise/locks for npm: tools. mise's
# minimum_release_age already gates those versions, and each bump writes a new directory.
git ls-files -z -- ':(glob)**/package.json' ':(exclude)home/.config/mise/locks/**' | (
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
