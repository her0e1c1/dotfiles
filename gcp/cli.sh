#!/usr/bin/env bash
set -euo pipefail

root=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
if [[ ${1:-} != dev ]]; then
  cd -- "$root"
fi
if [[ ! -x $root/.venv/bin/python ]]; then
  echo "Run mise run gcp:sync in the dotfiles checkout first." >&2
  exit 1
fi
exec "$root/.venv/bin/python" -E "$root/src" "$@"
