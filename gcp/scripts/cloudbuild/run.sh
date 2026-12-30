#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../../target-value.sh"

region=$(region_for_location "${LOCATION:?LOCATION is required}")
if [[ $2 != "--project=${CLOUDSDK_CORE_PROJECT:?}" || $3 != "--region=$region" ]]; then
  echo "The target project or region changed. Choose the trigger again." >&2
  exit 1
fi

id=$(gcloud builds triggers run "$@" --format='value(metadata.build.id)')
if [[ -z $id ]]; then
  echo "Cloud Build returned no build ID." >&2
  exit 1
fi
echo "Started build: $id"

timeout --foreground --kill-after=5s 60m bash scripts/cloudbuild/wait.sh "$id" "$region" || {
  status=$?
  if [[ $status == 124 || $status == 137 ]]; then
    echo "Timed out after 60 minutes waiting for build: $id" >&2
  fi
  exit "$status"
}
