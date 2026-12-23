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

files=(-f compose.yaml)
mode=${1:-}
case "$mode" in
cli) ;;
ops)
  files+=(-f compose.target.yaml -f compose.override.yaml)
  # A target's running SQL services do not appear in the operations file.
  export COMPOSE_IGNORE_ORPHANS=true
  ;;
sql) files+=(-f compose.target.yaml -f compose.override.yaml -f compose.sql.yaml) ;;
*)
  echo "usage: compose.sh {cli|ops|sql} <compose command> ..." >&2
  exit 2
  ;;
esac
shift

project=dev-gcp
case "$mode ${1:-}" in
# Sign-in and the host launcher own the shared credentials, independent of any target.
"cli "*) env_file=/dev/null ;;
*" pull") env_file=/dev/null ;;
*)
  env_file=$(./target.sh "${GCP_TARGET:-}")
  project="dev-gcp-$GCP_TARGET"
  # Down needs only the target name, so it works even if the file was removed.
  if [[ ${1:-} == down ]]; then
    env_file=/dev/null
  elif [[ ! -f $env_file ]]; then
    echo "Missing $env_file. Run 'mise run add-target $GCP_TARGET' and edit it first." >&2
    exit 2
  fi
  ;;
esac

# Pull and down use no setting, but Compose checks every ${VAR:?} in the files before it runs them.
if [[ ${1:-} == pull || ${1:-} == down ]]; then
  export GOOGLE_CLOUD_PROJECT=unused DEFAULT_LOCATION=unused INSTANCE_NAME=unused
fi

# -p wins even when the shell or the target file sets COMPOSE_PROJECT_NAME.
exec docker compose -p "$project" --env-file "$env_file" "${files[@]}" "$@"
