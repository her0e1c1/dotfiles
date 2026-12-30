#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
source ./region.sh
source ./target.sh
cd ..

env_file=$(target_file "${GCP_TARGET:-}")
if [[ ! -f $env_file ]]; then
  echo "Missing $env_file. Create it with: gcp target add $GCP_TARGET" >&2
  exit 2
fi

unset GOOGLE_CLOUD_PROJECT INSTANCE_NAME MYSQL_USER MYSQL_PWD MYSQL_DATABASE
location=$(python3 src/gcp_cli/target_env.py "$env_file" LOCATION)
LOCATION=$(region_for_location "$location")
export LOCATION

exec docker compose -p "dev-gcp-$GCP_TARGET" --env-file "$env_file" -f compose.sql.yaml "$@"
