#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 2 || $1 == -* || $2 == -* ]]; then
  echo "usage: $0 BACKUP_ID RESTORE_INSTANCE [gcloud sql backups restore flags...]" >&2
  echo "Restoring overwrites all data in RESTORE_INSTANCE." >&2
  echo "List backups with: gcloud sql backups list --instance=INSTANCE" >&2
  exit 1
fi

if [[ -z "${CLOUDSQL_CONNECTION_NAME:-}" ]]; then
  echo "CLOUDSQL_CONNECTION_NAME is required" >&2
  exit 1
fi

backup_id="${1}"
restore_instance="${2}"
shift 2
backup_instance="${BACKUP_INSTANCE:-${CLOUDSQL_CONNECTION_NAME##*:}}"

gcloud sql backups restore "${backup_id}" \
  --restore-instance="${restore_instance}" \
  --backup-instance="${backup_instance}" \
  "$@"
