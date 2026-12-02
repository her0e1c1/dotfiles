#!/bin/bash

set -euo pipefail

repo_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
envrc_target="$HOME/.envrc"

if [[ -e "$envrc_target" ]]; then
  echo "skipped: $envrc_target already exists"
else
  cp "$repo_dir/.envrc.example" "$envrc_target"
  echo "created: $envrc_target"
fi
