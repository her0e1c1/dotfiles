#!/usr/bin/env bash
set -euo pipefail

topic="${1:?usage: listen.sh <topic>}"
# Each run listens on its own subscription and deletes it on exit, so runs never share messages.
subscription="listen-${topic##*/}-$(date +%s)-$$"

gcloud pubsub subscriptions create "$subscription" \
  --topic "$topic"

cleanup() {
  gcloud pubsub subscriptions delete "$subscription" --quiet >/dev/null 2>&1 || true
}
trap cleanup EXIT
# Exit on a signal so polling stops and the EXIT trap deletes the subscription once.
trap 'exit 130' INT
trap 'exit 143' TERM

while true; do
  gcloud pubsub subscriptions pull "$subscription" \
    --auto-ack \
    --limit=100 \
    --format='value(message.data)' |
    while read -r message_data; do
      printf '%s' "$message_data" | base64 --decode
      printf '\n'
    done

  sleep 1
done
