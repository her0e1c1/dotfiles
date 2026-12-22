#!/usr/bin/env bash
# Resolve every operation from gcp/, even when a task runs from a subdirectory.
set -euo pipefail
cd "$(dirname "$0")"

# Compose prefers exported values over --env-file. Keep the project, instance and
# cluster together, and never mix the selected database with a host password.
unset GOOGLE_CLOUD_PROJECT DEFAULT_LOCATION CLUSTER_NAME GKE_LOCATION
unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
unset INSTANCE_NAME BACKUP_INSTANCE MACHINE_TYPE VERSION MYSQL_USER MYSQL_PWD MYSQL_DATABASE OUTPUT_FILE
unset COMPOSE_REMOVE_ORPHANS

files=(-f compose.yaml)
env_file=.env
case "${1:-}" in
cli)
  # Sign-in needs neither an operations project nor SQL settings.
  env_file=/dev/null
  export COMPOSE_IGNORE_ORPHANS=true
  ;;
ops)
  files+=(-f compose.override.yaml)
  # Long-running SQL services belong to the same project.
  export COMPOSE_IGNORE_ORPHANS=true
  ;;
sql)
  files+=(-f compose.sql.yaml)
  # Pull and teardown need the full service list even without a configured instance.
  if [[ ${2:-} == pull || ${2:-} == down ]]; then
    env_file=.env.example
  fi
  ;;
*)
  echo "usage: compose.sh {cli|ops|sql} <compose command> ..." >&2
  exit 2
  ;;
esac
shift

# Match compose.yaml even if .env sets COMPOSE_PROJECT_NAME. Teardown uses .env.example.
exec docker compose -p dev-gcp --env-file "$env_file" "${files[@]}" "$@"
