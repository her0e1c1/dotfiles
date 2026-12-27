#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

target=$(./target.sh "${GCP_TARGET:-}")
if [[ ! -f $target ]]; then
  echo "Missing $target. Create it with: gcp add-target $GCP_TARGET --project PROJECT_ID" >&2
  exit 2
fi

export PATH="$PWD/../my/bin:$PATH"
exec my --gcp sql "$target" -p "dev-gcp-$GCP_TARGET" --env-file /dev/null -f compose.sql.yaml "$@"
