#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

exec ./target-env.sh "${GCP_TARGET:-}" \
  docker compose -p "dev-gcp-${GCP_TARGET:-}" --env-file /dev/null -f compose.sql.yaml "$@"
