#!/usr/bin/env bash
# Check the target name in $1 and print its file, which is the same in every checkout.
# The file holds passwords, so it stays outside gcp/, which the containers mount.
set -euo pipefail
# Keep the filename check to ASCII in every shell locale.
export LC_ALL=C
if [[ ! ${1:-} =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
  echo "A target needs a name like foo-dev (lowercase letters, digits, '-' and '_', starting with a letter or digit)." >&2
  echo "Choose the target to use with gcloud_projects or GCP_TARGET. 'mise run add-target' adds one." >&2
  exit 2
fi
printf '%s\n' "$HOME/.config/gcp/$1.env"
