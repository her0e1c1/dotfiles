#!/usr/bin/env bash
set -euo pipefail

poll_interval_seconds="${POLL_INTERVAL_SECONDS:-10}"
instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

backup_id="$(
  gcloud sql backups create \
    --instance="${instance_name}" \
    --format='value(id)' \
    "$@"
)"

if [[ -z "${backup_id}" ]]; then
  echo "failed to create backup for instance ${instance_name}" >&2
  exit 1
fi

echo "Created backup ${backup_id} for instance ${instance_name}" >&2

while true; do
  status="$(
    gcloud sql backups describe "${backup_id}" \
      --instance="${instance_name}" \
      --format='value(status)'
  )"

  case "${status}" in
  SUCCESSFUL)
    echo "Backup ${backup_id} completed successfully" >&2
    exit 0
    ;;
  FAILED | DELETED | OBSOLETE | SKIPPED)
    echo "Backup ${backup_id} finished with status ${status}" >&2
    exit 1
    ;;
  "")
    echo "Backup ${backup_id} returned an empty status" >&2
    exit 1
    ;;
  esac

  sleep "${poll_interval_seconds}"
done
