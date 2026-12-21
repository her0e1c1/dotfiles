#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

# A synchronous `backups create` stops waiting after 10 minutes, so start the backup with --async
# and wait on its operation without a time limit.
operation="$(
  gcloud sql backups create \
    --instance="${instance_name}" \
    --async \
    --format='value(name)' \
    "$@"
)"

gcloud sql operations wait "${operation}" --timeout=unlimited
