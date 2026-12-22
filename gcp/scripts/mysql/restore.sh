#!/usr/bin/env bash
set -euo pipefail

project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
backup_instance="${BACKUP_INSTANCE:-${INSTANCE_NAME:?INSTANCE_NAME is required}}"

# A restore overwrites the data of the restore instance, so the backup and the target are never defaulted.
if [[ $# -ne 2 || -z "$1" || -z "$2" || "$1" == -* || "$2" == -* ]]; then
  echo "usage: restore.sh <backup-id> <restore-instance>" >&2
  echo "List the backup IDs with: gcloud sql backups list --project=$project --instance=$backup_instance" >&2
  exit 2
fi
backup_id="${1}"
restore_instance="${2}"

echo "Restoring backup $backup_id from $project/$backup_instance to $project/$restore_instance" >&2
gcloud sql backups restore "${backup_id}" \
  --project="$project" \
  --restore-instance="${restore_instance}" \
  --backup-instance="${backup_instance}"
