#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

users=$(docker ps --all --quiet --filter volume=gcloud_config --filter volume=kube_config)
if [[ -n $users ]]; then
  echo "Credentials are in use. Exit CLI sessions and run 'gcp sql-down' for each active target." >&2
  exit 1
fi
docker compose -p dev-gcp -f compose.yaml down -v
