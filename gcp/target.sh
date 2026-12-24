#!/usr/bin/env bash
# Check that $1 is a project ID and print the file of that target, which is the same in every checkout.
# The file holds passwords, so it stays outside gcp/, which the containers mount.
set -euo pipefail
# Keep the filename check to ASCII in every shell locale.
export LC_ALL=C
if [[ ! ${1:-} =~ ^[a-z][a-z0-9-]{4,28}[a-z0-9]$ ]]; then
  echo "A target is a project ID like my-project-dev: 6 to 30 lowercase letters, digits and hyphens, starting with a letter and not ending with a hyphen." >&2
  echo "Choose the target to use with gcp_use or GCP_TARGET. 'gcp add-target' adds one." >&2
  exit 2
fi
printf '%s\n' "$HOME/.config/gcp/$1.env"
