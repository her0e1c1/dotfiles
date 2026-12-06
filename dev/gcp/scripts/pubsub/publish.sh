#!/usr/bin/env bash
set -euo pipefail

: "${PUBSUB_TOPIC:?PUBSUB_TOPIC is required}"
json_data="${1:-${JSON_DATA:?JSON_DATA or the first argument is required}}"

gcloud pubsub topics publish "${PUBSUB_TOPIC}" --message="${json_data}"
