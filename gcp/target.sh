#!/usr/bin/env bash
# Use one file name and one Compose project name for each target, in every checkout.
set -euo pipefail
# Keep the filename check to ASCII in every shell locale.
export LC_ALL=C
if [[ ! ${GCP_TARGET:-} =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
  echo "Set GCP_TARGET to a name like foo-dev (lowercase letters, digits, '-' and '_', starting with a letter or digit)." >&2
  exit 2
fi
printf '%s\n' "$HOME/dotfiles/gcp/projects/$GCP_TARGET.env"
