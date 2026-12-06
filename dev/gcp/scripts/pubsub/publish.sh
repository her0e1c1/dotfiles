#!/usr/bin/env bash
set -euo pipefail

if [[ -z "${PUBSUB_TOPIC:-}" ]]; then
  echo "PUBSUB_TOPIC is required" >&2
  exit 1
fi

json_data="${1:-${JSON_DATA:-}}"

if [[ -z "${json_data}" ]]; then
  echo "JSON_DATA is required" >&2
  exit 1
fi

gcloud pubsub topics publish "${PUBSUB_TOPIC}" --message="${json_data}"
