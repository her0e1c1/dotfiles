#!/usr/bin/env bash
set -euo pipefail

topic="${1:?usage: listen.sh <topic>}"
# Separate containers can have the same PID and start time. Leave room for a random suffix
# within Pub/Sub's 255-character subscription ID limit, even for a long topic name.
topic_name="${topic##*/}"
subscription="listen-${topic_name:0:200}-$(od -An -N16 -tx1 /dev/urandom | tr -d '[:space:]')"

gcloud pubsub subscriptions create "$subscription" \
  --topic "$topic"

cleanup() {
  if ! gcloud pubsub subscriptions delete "$subscription" --quiet >/dev/null 2>&1; then
    echo "Warning: could not delete subscription $subscription" >&2
  fi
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
