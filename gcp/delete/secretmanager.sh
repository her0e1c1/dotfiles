#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
start_batch

secrets_at() {
  local location=$1 action=$2
  shift 2
  if [[ $location == global ]]; then
    gcloud secrets "$action" "${scope[@]}" "$@"
  else
    CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER="https://secretmanager.$location.rep.googleapis.com/" \
      gcloud secrets "$action" "${scope[@]}" --location="$location" "$@"
  fi
}

export CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER=https://secretmanager.googleapis.com/
regions=$(gcloud secrets locations list "${scope[@]}" '--format=get(locationId)')
[[ -n $regions ]] || die "Could not determine Secret Manager locations."
multi_regions=(us eu ca in)
replication_only_region=europe-north1
locations=$(printf '%s\n' "$regions" global "${multi_regions[@]}" | sort -u)

names=()
etags=()
sources=()
while IFS= read -r location; do
  [[ $location =~ ^[a-z]+(-[a-z0-9]+)*$ ]] || die "Invalid Secret Manager location: $location."
  [[ $location != "$replication_only_region" ]] || continue
  collection=secrets
  [[ $location == global ]] || collection="locations/$location/secrets"
  listing=$(secrets_at "$location" list '--format=get(name,etag)' </dev/null)
  [[ -n $listing ]] || continue
  while IFS=$'\t' read -r name etag; do
    validate_resource "$name" "$collection"
    [[ -n $etag && $etag != *$'\t'* ]] || die "Could not verify the ETag for $name."
    names+=("$name")
    etags+=("$etag")
    sources+=("$location")
  done <<<"$listing"
done <<<"$locations"

echo "Secret Manager secrets: ${#names[@]}"
for name in "${names[@]}"; do
  echo "$name"
done
echo "Deleting a secret permanently destroys all of its versions."
confirm_batch "${#names[@]}" "${#names[@]} Secret Manager secrets and all their versions" "$@"

for index in "${!names[@]}"; do
  secrets_at "${sources[index]}" delete --etag="${etags[index]}" -- "${names[index]##*/}"
done
