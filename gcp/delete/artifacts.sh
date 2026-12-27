#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
start_batch

diagnostics=$(mktemp)
trap 'rm -f "$diagnostics"' EXIT
status=0
listing=$(CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS=never gcloud artifacts repositories list --location=all --verbosity=warning "${scope[@]}" '--format=get(name)' 2>"$diagnostics") || status=$?
cat "$diagnostics" >&2
((status == 0)) || exit "$status"
if grep -q '^WARNING:' "$diagnostics"; then
  die "Could not list every Artifact Registry location. Nothing deleted."
fi

mapfile -t repositories < <(printf '%s' "$listing")
locations=()
for name in "${repositories[@]}"; do
  IFS=/ read -r _ _ _ location _ <<<"$name"
  [[ $location =~ ^[a-z0-9]+(-[a-z0-9]+)*$ ]] || die "Invalid Artifact Registry location in $name."
  validate_resource "$name" "locations/$location/repositories"
  locations+=("$location")
done

echo "Artifact Registry repositories: ${#repositories[@]}"
for name in "${repositories[@]}"; do
  echo "$name"
done
echo "Deleting repositories removes their stored artifacts and breaks references to them."
confirm_batch "${#repositories[@]}" "${#repositories[@]} Artifact Registry repositories" "$@"

for index in "${!repositories[@]}"; do
  name=${repositories[index]}
  gcloud artifacts repositories delete "${name##*/}" --location="${locations[index]}" "${scope[@]}"
done
