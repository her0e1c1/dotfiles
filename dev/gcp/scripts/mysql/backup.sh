#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"
# Seconds to wait for the backup. The backup keeps running in Cloud SQL after the wait stops.
timeout="${BACKUP_TIMEOUT:-3600}"

# A synchronous `backups create` stops waiting after 10 minutes, so start the backup with --async
# and wait on its operation for up to ${timeout} seconds.
operation="$(
  gcloud sql backups create \
    --instance="${instance_name}" \
    --async \
    --format='value(name)' \
    "$@"
)"

# `operations wait` exits non-zero when the operation fails, has an unknown status, or outlasts
# the timeout, but it does not always name the operation or its status, so print both.
if ! gcloud sql operations wait "${operation}" --timeout="${timeout}"; then
  status="$(gcloud sql operations describe "${operation}" --format='value(status)' || true)"
  echo "backup operation ${operation} did not finish successfully; last status: ${status:-unknown}" >&2
  exit 1
fi
