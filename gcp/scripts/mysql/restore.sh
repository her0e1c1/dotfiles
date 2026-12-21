#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"
backup_instance="${BACKUP_INSTANCE:-${instance_name}}"

# A restore overwrites the data of the restore instance, so the backup and the target are never defaulted.
if [[ $# -lt 2 || "${1}" == -* || "${2}" == -* ]]; then
  echo "usage: restore.sh <backup-id> <restore-instance> [gcloud flags...]" >&2
  echo "List the backup IDs with: gcloud sql backups list --instance=${backup_instance}" >&2
  exit 2
fi
backup_id="${1}"
restore_instance="${2}"
shift 2

gcloud sql backups restore "${backup_id}" \
  --restore-instance="${restore_instance}" \
  --backup-instance="${backup_instance}" \
  "$@"
