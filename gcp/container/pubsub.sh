#!/usr/bin/env bash
set -euo pipefail

topic="${1:?usage: gcp pubsub listen <topic>}"
topic_name="${topic##*/}"
subscription="listen-${topic_name:0:200}-$(od -An -N16 -tx1 /dev/urandom | tr -d '[:space:]')"

gcloud pubsub subscriptions create "$subscription" \
  --topic "$topic" \
  --expiration-period=1d \
  --message-retention-duration=10m

cleanup() {
  if ! gcloud pubsub subscriptions delete "$subscription" --quiet >/dev/null 2>&1; then
    echo "Warning: could not delete subscription $subscription" >&2
  fi
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

while true; do
  gcloud pubsub subscriptions pull "$subscription" \
    --auto-ack \
    --limit=100 \
    --format='value(message.data.decode(base64).decode(utf-8))'

  sleep 1
done
