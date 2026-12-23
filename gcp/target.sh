#!/usr/bin/env bash
# Use one file name and one Compose project name for each target, in every checkout.
# The file holds passwords, so it stays outside gcp/, which the containers mount.
set -euo pipefail
# Keep the filename check to ASCII in every shell locale.
export LC_ALL=C
if [[ ! ${GCP_TARGET:-} =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
  echo "Set GCP_TARGET to a name like foo-dev (lowercase letters, digits, '-' and '_', starting with a letter or digit)." >&2
  echo "To start, run 'GCP_TARGET=foo-dev mise run init', then edit the file it prints." >&2
  exit 2
fi
printf '%s\n' "$HOME/.config/gcp/$GCP_TARGET.env"
