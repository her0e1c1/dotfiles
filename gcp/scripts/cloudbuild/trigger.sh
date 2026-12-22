#!/usr/bin/env bash
set -euo pipefail

trigger="${1:?usage: trigger.sh <trigger-id-or-name>}"
: "${DEFAULT_LOCATION:?DEFAULT_LOCATION is required}"

build_id="$(
  gcloud builds triggers run "$trigger" \
    --region "$DEFAULT_LOCATION" \
    --format='value(metadata.build.id)'
)"

if [[ -z "$build_id" ]]; then
  echo "Failed to get build_id from gcloud builds triggers run output" >&2
  exit 1
fi

echo "Started build: $build_id"

# Bound the entire wait, including a stalled log stream or status request. Without --foreground,
# timeout moves the wait to its own process group, where Ctrl-C cannot reach it. At the deadline
# timeout stops only wait.sh, and gcloud ends with the container. The remote build continues.
if timeout --foreground --kill-after=5s 60m bash "$(dirname "$0")/wait.sh" "$build_id"; then
  exit 0
else
  result=$?
  if [[ "$result" == 124 || "$result" == 137 ]]; then
    echo "Timed out after 60 minutes waiting for build: $build_id" >&2
  fi
  exit 1
fi
