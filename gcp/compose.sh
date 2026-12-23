#!/usr/bin/env bash
# Resolve every command from this checkout's gcp/ directory.
set -euo pipefail
cd "$(dirname "$0")"

mode=${1:-}
action=${2:-}
project=dev-gcp
env_file=/dev/null
files=(-f compose.yaml)

# Compose prefers exported values over --env-file. Never mix a target with host credentials.
unset GOOGLE_CLOUD_PROJECT DEFAULT_LOCATION CLUSTER_NAME GKE_LOCATION COMPOSE_REMOVE_ORPHANS
unset INSTANCE_NAME BACKUP_INSTANCE MACHINE_TYPE VERSION MYSQL_USER MYSQL_PWD MYSQL_DATABASE
if [[ $mode != host ]]; then
  unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
fi

# Down needs a valid name, but can stop a target after its file has been deleted.
use_target() {
  env_file=$(./target.sh "${GCP_TARGET:-}")
  if [[ $action == down ]]; then
    env_file=/dev/null
  elif [[ ! -f $env_file ]]; then
    echo "Missing $env_file. Run 'mise run add-target $GCP_TARGET' in $PWD and edit it first." >&2
    exit 2
  else
    files+=(-f compose.target.yaml)
  fi
}

case "$mode" in
cli) unset GCP_TARGET ;;
host) [[ -z ${GCP_TARGET:-} ]] || use_target ;;
ops | sql)
  if [[ $action == pull ]]; then
    unset GCP_TARGET
  else
    use_target
    project="dev-gcp-$GCP_TARGET"
  fi
  files+=(-f compose.ops.yaml)
  if [[ $mode == sql ]]; then
    files+=(-f compose.sql.yaml)
  else
    # SQL services may be running on this network.
    export COMPOSE_IGNORE_ORPHANS=true
  fi
  ;;
*)
  echo "usage: compose.sh {host|cli|ops|sql} <compose command> ..." >&2
  exit 2
  ;;
esac
shift

# Compose checks the proxy settings even when no service will start.
if [[ $mode == sql && ($action == pull || $action == down) ]]; then
  export GOOGLE_CLOUD_PROJECT=unused DEFAULT_LOCATION=unused INSTANCE_NAME=unused
fi

# -p wins even when the shell or the target file sets COMPOSE_PROJECT_NAME.
exec docker compose -p "$project" --env-file "$env_file" "${files[@]}" "$@"
