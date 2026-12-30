#!/usr/bin/env bash
set -euo pipefail
source "$(dirname "$0")/../../target-value.sh"

trigger="${1:?usage: trigger.sh <trigger-id-or-name> [substitutions]}"
region=$(region_for_location "${LOCATION:?LOCATION is required}")

build_id="$(
  gcloud builds triggers run "$trigger" \
    --region "$region" \
    ${2+"--substitutions=$2"} \
    --format='value(metadata.build.id)'
)"

if [[ -z "$build_id" ]]; then
  echo "Failed to get build_id from gcloud builds triggers run output" >&2
  exit 1
fi

echo "Started build: $build_id"

if timeout --foreground --kill-after=5s 60m bash "$(dirname "$0")/wait.sh" "$build_id" "$region"; then
  exit 0
else
  result=$?
  if [[ "$result" == 124 || "$result" == 137 ]]; then
    echo "Timed out after 60 minutes waiting for build: $build_id" >&2
  fi
  exit 1
fi
