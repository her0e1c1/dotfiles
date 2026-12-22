#!/usr/bin/env bash
# Resolve every operation from gcp/, even when a task runs from a subdirectory.
set -euo pipefail
cd "$(dirname "$0")"

# Compose prefers exported values over --env-file. Keep the project, instance and
# cluster together, and never mix the selected database with a host password.
unset GOOGLE_CLOUD_PROJECT DEFAULT_LOCATION CLUSTER_NAME GKE_LOCATION
unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
unset INSTANCE_NAME BACKUP_INSTANCE MACHINE_TYPE VERSION MYSQL_USER MYSQL_PWD MYSQL_DATABASE
unset COMPOSE_REMOVE_ORPHANS

project=dev-gcp
files=(-f compose.yaml)
case "${1:-}" in
cli)
  # Sign-in and the host launcher own the shared credentials, independent of any target.
  env_file=/dev/null
  export COMPOSE_IGNORE_ORPHANS=true
  ;;
ops | sql)
  files+=(-f compose.override.yaml)
  if [[ $1 == sql ]]; then
    files+=(-f compose.sql.yaml)
  else
    # A target's running SQL services do not appear in the operations file.
    export COMPOSE_IGNORE_ORPHANS=true
  fi

  # Pull needs no target. Down needs the name even if the file was removed.
  if [[ ${2:-} == pull ]]; then
    unset GCP_TARGET
  else
    env_file=$(./target.sh)
    project="dev-gcp-$GCP_TARGET"
  fi
  if [[ ${2:-} == pull || ${2:-} == down ]]; then
    env_file=.env.example
  elif [[ ! -f $env_file ]]; then
    echo "Missing $env_file. Run 'GCP_TARGET=$GCP_TARGET mise run env' and edit it first." >&2
    exit 2
  fi
  ;;
*)
  echo "usage: compose.sh {cli|ops|sql} <compose command> ..." >&2
  exit 2
  ;;
esac
shift

# -p wins even when the shell or the target file sets COMPOSE_PROJECT_NAME.
exec docker compose -p "$project" --env-file "$env_file" "${files[@]}" "$@"
