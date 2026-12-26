#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

env_file=$(./target.sh "${GCP_TARGET:-}")
if [[ ! -f $env_file ]]; then
  echo "Missing $env_file. Create it with: gcp add-target $GCP_TARGET --project PROJECT_ID" >&2
  exit 2
fi

unset GOOGLE_CLOUD_PROJECT DEFAULT_LOCATION INSTANCE_NAME MYSQL_USER MYSQL_PWD MYSQL_DATABASE

exec docker compose -p "dev-gcp-$GCP_TARGET" --env-file "$env_file" -f compose.sql.yaml "$@"
