#!/usr/bin/env bash
set -euo pipefail

# README.md covers install, tasks, and layout only. Details belong in .env.example, task
# descriptions, or docs/, so a long README fails the check.
max=80

root=$(git rev-parse --show-toplevel)
cd "$root"
lines=$(($(wc -l <README.md)))
if ((lines > max)); then
  echo "README.md has $lines lines, over $max. Move details to .env.example, a task description, or docs/." >&2
  exit 1
fi
