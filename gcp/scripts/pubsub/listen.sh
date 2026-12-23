#!/usr/bin/env bash
set -euo pipefail

topic="${1:?usage: listen.sh <topic>}"
# Separate containers can have the same PID and start time. Leave room for a random suffix
# within Pub/Sub's 255-character subscription ID limit, even for a long topic name.
topic_name="${topic##*/}"
subscription="listen-${topic_name:0:200}-$(od -An -N16 -tx1 /dev/urandom | tr -d '[:space:]')"

# A killed container cannot delete its subscription. Let Pub/Sub delete it after the shortest
# period it accepts, and keep its unread messages only for the shortest time too.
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
# Exit on a signal so polling stops and the EXIT trap deletes the subscription once.
trap 'exit 130' INT
trap 'exit 143' TERM

while true; do
  # Decode as gcloud's default table does. A second decode of the output would fail.
  gcloud pubsub subscriptions pull "$subscription" \
    --auto-ack \
    --limit=100 \
    --format='value(message.data.decode(base64).decode(utf-8))'

  sleep 1
done
