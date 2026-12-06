#!/usr/bin/env bash
set -euo pipefail

: "${PUBSUB_TOPIC:?PUBSUB_TOPIC is required}"
: "${PUBSUB_SUBSCRIPTION:?PUBSUB_SUBSCRIPTION is required}"

gcloud pubsub subscriptions create "$PUBSUB_SUBSCRIPTION" \
  --topic "$PUBSUB_TOPIC"

# Delete only the subscription this run created, never one that already existed.
cleanup() {
  gcloud pubsub subscriptions delete "$PUBSUB_SUBSCRIPTION" --quiet >/dev/null 2>&1 || true
}
trap cleanup EXIT INT TERM

while true; do
  gcloud pubsub subscriptions pull "$PUBSUB_SUBSCRIPTION" \
    --auto-ack \
    --limit=100 \
    --format='value(message.data)' |
    while read -r message_data; do
      printf '%s' "$message_data" | base64 --decode
      printf '\n'
    done

  sleep 1
done
