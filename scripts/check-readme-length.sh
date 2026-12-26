#!/usr/bin/env bash
set -euo pipefail

max=80

cd "$(git rev-parse --show-toplevel)"
lines=$(($(wc -l <README.md)))
if ((lines > max)); then
  echo "README.md has $lines lines, over $max. Move details to .env.example, a task description, or docs/." >&2
  exit 1
fi
