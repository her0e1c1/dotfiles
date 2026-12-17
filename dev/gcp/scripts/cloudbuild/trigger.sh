#!/usr/bin/env bash
set -euo pipefail

trigger="${1:?usage: trigger.sh <trigger-id-or-name>}"
: "${CLOUDBUILD_REGION:?CLOUDBUILD_REGION is required}"

build_id="$(
  gcloud builds triggers run "$trigger" \
    --region "$CLOUDBUILD_REGION" \
    --format='value(metadata.build.id)'
)"

if [[ -z "$build_id" ]]; then
  echo "Failed to get build_id from gcloud builds triggers run output" >&2
  exit 1
fi

echo "Started build: $build_id"

# A failed log stream says nothing about the build itself, so report the build's own result anyway.
if ! gcloud beta builds log "$build_id" \
  --region "$CLOUDBUILD_REGION" \
  --stream; then
  echo "Warning: could not stream the logs of build $build_id. Waiting for its final status." >&2
fi

# gcloud has no command that waits for a build, so poll its status for up to 60 minutes.
interval=10
wait_seconds=3600
for ((waited = 0; ; waited += interval)); do
  if ! status="$(
    gcloud builds describe "$build_id" \
      --region "$CLOUDBUILD_REGION" \
      --format='value(status)'
  )"; then
    echo "Could not get the status of build: $build_id" >&2
    exit 1
  fi

  case "$status" in
  SUCCESS)
    echo "Build succeeded: $build_id"
    exit 0
    ;;
  STATUS_UNKNOWN | PENDING | QUEUED | WORKING) ;;
  *)
    echo "Build finished with status=$status: $build_id" >&2
    exit 1
    ;;
  esac

  if ((waited >= wait_seconds)); then
    echo "Build still has status=$status after $((wait_seconds / 60)) minutes: $build_id" >&2
    exit 1
  fi
  sleep "$interval"
done
