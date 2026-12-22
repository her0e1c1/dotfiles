#!/usr/bin/env bash
set -euo pipefail

topic="${1:?usage: publish.sh <topic> <json>}"
json_data="${2:?usage: publish.sh <topic> <json>}"

gcloud pubsub topics publish "${topic}" --message="${json_data}"
