#!/usr/bin/env bash
set -euo pipefail

project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

# Keep the project and operation ID format fixed across create, wait and describe.
for arg in "$@"; do
  case "$arg" in
  --description=?* | --location=?*) ;;
  *)
    echo "usage: backup.sh [--description=TEXT] [--location=LOCATION]" >&2
    exit 2
    ;;
  esac
done

echo "Backing up Cloud SQL instance $project/$instance_name" >&2

# A synchronous `backups create` stops waiting after 10 minutes, so start the backup with --async
# and wait on its operation for up to an hour.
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
