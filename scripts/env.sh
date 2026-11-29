#!/bin/bash

set -euo pipefail

repo_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
envrc_source="$repo_dir/.envrc.example"
envrc_target="${ENVRC_TARGET-$HOME/.envrc}"

if [[ ! -f "$envrc_source" ]]; then
  echo "missing: $envrc_source" >&2
  exit 1
fi

if [[ -e "$envrc_target" ]]; then
  echo "skipped: $envrc_target already exists"
else
  cp "$envrc_source" "$envrc_target"
  echo "created: $envrc_target"
fi
