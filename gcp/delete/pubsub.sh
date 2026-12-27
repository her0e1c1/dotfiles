#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
start_batch

list_resources() {
  local kind=$1 listing name
  local -n resources=$kind
  listing=$(gcloud pubsub "$kind" list "${scope[@]}" '--format=get(name)')
  mapfile -t resources < <(printf '%s' "$listing")
  for name in "${resources[@]}"; do
    validate_resource "$name" "$kind"
  done
}

subscriptions=()
topics=()
list_resources subscriptions
list_resources topics

echo "Pub/Sub subscriptions: ${#subscriptions[@]}"
for name in "${subscriptions[@]}"; do
  echo "$name"
done
echo "Pub/Sub topics: ${#topics[@]}"
for name in "${topics[@]}"; do
  echo "$name"
done
echo "Deleting subscriptions discards their backlog. Deleting topics detaches remaining subscriptions, including those in other projects."
total=$((${#subscriptions[@]} + ${#topics[@]}))
confirm_batch "$total" "${#subscriptions[@]} Pub/Sub subscriptions and ${#topics[@]} topics" "$@"

for name in "${subscriptions[@]}"; do
  gcloud pubsub subscriptions delete "${name##*/}" "${scope[@]}"
done
for name in "${topics[@]}"; do
  gcloud pubsub topics delete "${name##*/}" "${scope[@]}"
done
