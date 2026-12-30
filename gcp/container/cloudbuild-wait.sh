#!/usr/bin/env bash
set -euo pipefail

build_id="${1:?usage: cloudbuild-wait.sh <build-id> <region>}"
region=${2:?}

if ! gcloud beta builds log "$build_id" \
  --region "$region" \
  --stream; then
  echo "Warning: could not stream the logs of build $build_id. Waiting for its final status." >&2
fi

while true; do
  if ! status="$(
    gcloud builds describe "$build_id" \
      --region "$region" \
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

  sleep 10
done
