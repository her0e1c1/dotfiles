#!/usr/bin/env bash
# Run a Compose command on the Cloud SQL services of the target in GCP_TARGET. Example: sql.sh ps
set -euo pipefail
cd "$(dirname "$0")"

env_file=$(./target.sh "${GCP_TARGET:-}")
if [[ ! -f $env_file ]]; then
  echo "Missing $env_file. Create it with: gcp add-target $GCP_TARGET --project PROJECT_ID" >&2
  exit 2
fi

# Compose prefers exported values over --env-file. Keep the project and the instance together,
# and never mix the selected database with a host password.
unset GOOGLE_CLOUD_PROJECT DEFAULT_LOCATION INSTANCE_NAME MYSQL_USER MYSQL_PWD MYSQL_DATABASE

# Each target has its own proxy, network and Adminer.
# -p and -f win even when the shell or the target file sets COMPOSE_PROJECT_NAME or COMPOSE_FILE.
exec docker compose -p "dev-gcp-$GCP_TARGET" --env-file "$env_file" -f compose.sql.yaml "$@"
