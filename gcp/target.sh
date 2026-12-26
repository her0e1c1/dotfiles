#!/usr/bin/env bash
set -euo pipefail
# Keep the filename check to ASCII in every shell locale.
export LC_ALL=C
if [[ ! ${1:-} =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
  echo "A target needs a name like dev (lowercase letters, digits, '-' and '_', starting with a letter or digit)." >&2
  echo "Choose the target to use with gcp_use or GCP_TARGET. 'gcp add-target' adds one." >&2
  exit 2
fi
printf '%s\n' "$HOME/.config/gcp/$1.env"
