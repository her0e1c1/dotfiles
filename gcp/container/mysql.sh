#!/usr/bin/env bash
set -euo pipefail

backup() {
  local arg operation status
  local project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
  local instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

  for arg in "$@"; do
    case "$arg" in
    --description=?* | --location=?*) ;;
    *)
      echo "Usage: mysql.sh backup [--description=TEXT] [--location=LOCATION]" >&2
      exit 2
      ;;
    esac
  done

  echo "Backing up Cloud SQL instance $project/$instance_name" >&2

  operation="$(
    gcloud sql backups create \
      --project="$project" \
      --instance="${instance_name}" \
      --async \
      --format='value(name)' \
      "$@"
  )"

  if [[ -z "$operation" ]]; then
    echo "No operation ID returned. Check backups for $project/$instance_name before retrying." >&2
    exit 1
  fi

  if ! gcloud sql operations wait "$operation" --project="$project" --timeout=3600; then
    status="$(gcloud sql operations describe "$operation" --project="$project" --format='value(status)')" || status=unknown
    echo "Backup operation $operation did not finish successfully. Last status: $status" >&2
    exit 1
  fi
}

upgrade_check() (
  : "${OUTPUT_FILE:?OUTPUT_FILE is required}"
  report_dir="$(mktemp -d "${OUTPUT_FILE}.XXXXXX")"
  trap 'rm -rf -- "$report_dir"' EXIT

  printf '%s\n' "${MYSQL_PWD}" |
    mysqlsh \
      --mysql \
      --host="${MYSQL_HOST}" \
      --port="${MYSQL_PORT}" \
      --user="${MYSQL_USER}" \
      --passwords-from-stdin \
      -- util check-for-server-upgrade "$@" |
    tee "$report_dir/report"
  mv -- "$report_dir/report" "$OUTPUT_FILE"
)

case ${1:-} in
backup) backup "${@:2}" ;;
client | upgrade-check)
  : "${MYSQL_USER:?MYSQL_USER is required}"
  : "${MYSQL_PWD:?MYSQL_PWD is required}"
  if [[ $1 == upgrade-check ]]; then
    upgrade_check "${@:2}"
  else
    exec mysql \
      --protocol=TCP \
      -h "$MYSQL_HOST" \
      -P "$MYSQL_PORT" \
      -u "$MYSQL_USER" \
      ${MYSQL_DATABASE:+"$MYSQL_DATABASE"} \
      "${@:2}"
  fi
  ;;
*)
  echo "Usage: mysql.sh backup|client|upgrade-check [args...]" >&2
  exit 2
  ;;
esac
