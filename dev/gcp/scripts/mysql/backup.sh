#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

# A synchronous `backups create` stops waiting after 10 minutes, so start the backup with --async
# and wait on its operation for up to an hour.
operation="$(
  gcloud sql backups create \
    --instance="${instance_name}" \
    --async \
    --format='value(name)' \
    "$@"
)"

if ! gcloud sql operations wait "${operation}" --timeout=3600; then
  echo "backup operation ${operation} did not finish successfully; last status: $(gcloud sql operations describe "${operation}" --format='value(status)')" >&2
  exit 1
fi
