#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
start_batch
export CLOUDSDK_RUN_PLATFORM=managed CLOUDSDK_RUN_NAMESPACE="$project"

list_resources() {
  local kind=$1 fields=$3 listing namespace name location parent key
  local -n resources=$2
  local -A seen=()
  local region='[a-z]+(-[a-z]+)+[0-9]+'
  local id='^[a-z]([a-z0-9-]{0,47}[a-z0-9])?$'
  [[ $kind != jobs ]] || id='^[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?$'
  listing=$(list_all_locations 'Cloud Run' "get[separator=\"|\"](metadata.namespace,metadata.name,$fields)" run "$kind" list)
  [[ -n $listing ]] || return 0
  while IFS='|' read -r namespace name location parent; do
    [[ ($namespace == "$project_number" || $namespace == "$project") && $name =~ $id ]] ||
      die "Unexpected Cloud Run resource in $kind for $project: $namespace/$name. Nothing deleted."
    if [[ $kind == multi-region-services ]]; then
      [[ $location =~ ^$region(,$region)*$ ]] || die "Invalid Cloud Run regions for $name: $location."
      key=$name
      multi_regions[$name]=$location
    else
      if [[ $kind == services && $location == global && -n ${multi_regions[$name]:-} ]]; then
        continue
      fi
      [[ $location =~ ^$region$ ]] || die "Invalid Cloud Run region for $name: $location."
      if [[ $kind == services && ,${multi_regions[$name]:-}, == *",$location,"* ]]; then
        continue
      fi
      [[ -z $parent ]] || die "Could not verify the multi-region service for $location/$name. Nothing deleted."
      key=$location/$name
    fi
    [[ -z ${seen[$key]:-} ]] || die "Duplicate Cloud Run resource in $kind: $key. Nothing deleted."
    seen[$key]=1
    resources+=("$location/$name")
  done <<<"$listing"
}

declare -A multi_regions=()
multi_services=()
services=()
jobs=()
list_resources multi-region-services multi_services 'metadata.annotations."run.googleapis.com/regions"'
list_resources services services 'region,metadata.labels."run.googleapis.com/multi-region-id"'
list_resources jobs jobs region

service_count=$((${#multi_services[@]} + ${#services[@]}))
echo "Cloud Run services: $service_count"
for item in "${multi_services[@]}"; do
  echo "$item (multi-region)"
done
for item in "${services[@]}"; do
  echo "$item"
done
echo "Cloud Run jobs: ${#jobs[@]}"
for item in "${jobs[@]}"; do
  echo "$item"
done
echo "Deleting services removes all revisions. Deleting jobs stops all running executions."
confirm_batch "$((service_count + ${#jobs[@]}))" "$service_count Cloud Run services and ${#jobs[@]} jobs" "$@"

for item in "${multi_services[@]}"; do
  gcloud run multi-region-services delete "${item##*/}" "${scope[@]}"
done
for item in "${services[@]}"; do
  gcloud run services delete "${item##*/}" --region="${item%/*}" "${scope[@]}"
done
for item in "${jobs[@]}"; do
  gcloud run jobs delete "${item##*/}" --region="${item%/*}" "${scope[@]}"
done
