#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C
if [[ ! ${1:-} =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
  echo "A target needs a name like dev (lowercase letters, digits, '-' and '_', starting with a letter or digit)." >&2
  echo "Choose the target to use with gcp use or GCP_TARGET. 'gcp target add' adds one." >&2
  exit 2
fi
printf '%s\n' "$HOME/.config/gcp/$1.env"
