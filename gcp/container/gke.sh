#!/usr/bin/env bash
set -euo pipefail

case ${1:-} in
auth) [[ $# == 1 ]] ;;
network) [[ $# == 1 || ($# == 2 && $2 == --dry-run) ]] ;;
*) false ;;
esac || {
  echo "Usage: gke.sh auth | network [--dry-run]" >&2
  exit 2
}

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${LOCATION:?LOCATION is required}"
: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
python=/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
cluster="$CLOUDSDK_CORE_PROJECT/$LOCATION/$CLUSTER_NAME"
scope=(--project "$CLOUDSDK_CORE_PROJECT" --location "$LOCATION")
if [[ $1 == auth ]]; then
  exec gcloud container clusters get-credentials "$CLUSTER_NAME" "${scope[@]}"
fi

mode=${2:-}
: "${CLOUDSDK_CONFIG:?CLOUDSDK_CONFIG is required}"
record="$CLOUDSDK_CONFIG/authorized-cidr/${CLOUDSDK_CORE_PROJECT}_${LOCATION}_$CLUSTER_NAME"

public_cidr() {
  local ip
  ip=$(curl -fsSL https://api.ipify.org) || return
  if [[ ! $ip =~ ^[0-9]+(\.[0-9]+){3}$ ]]; then
    echo "Failed to detect a valid IPv4 address: $ip" >&2
    return 1
  fi
  echo "$ip/32"
}

network_plan() {
  local cluster_json
  if ! cluster_json=$(gcloud container clusters describe "$CLUSTER_NAME" "${scope[@]}" \
    --format='json(etag,controlPlaneEndpointsConfig.ipEndpointsConfig.authorizedNetworksConfig)'); then
    echo "Failed to read the authorized networks of cluster $cluster" >&2
    return 1
  fi
  "$python" "$(dirname "$0")/network-plan.py" "$current_cidr" "$previous_cidr" <<<"$cluster_json"
}

prepare_record() {
  [[ ! -d $record ]] || return 1
  mkdir -p "$(dirname "$record")" || return 1
  new_record=$(mktemp "$record.XXXXXX") || return 1
  trap 'rm -f "$new_record"' EXIT
  echo "$current_cidr" >"$new_record"
}

record_error() {
  local command="rm -f $record"
  if [[ -n $add_cidr ]]; then
    command="echo $add_cidr >$record"
  fi
  echo "$1 correct the record in \`gcp dev\`: $command" >&2
  exit 1
}

update_cluster() {
  local token response operation
  token=$(gcloud auth print-access-token)
  if ! response=$(curl -sS --fail-with-body -X PUT --json "$request" -H @- \
    "https://container.googleapis.com/v1/projects/$CLOUDSDK_CORE_PROJECT/locations/$LOCATION/clusters/$CLUSTER_NAME" \
    <<<"Authorization: Bearer $token"); then
    echo "$response" >&2
    if [[ $response == *'"ABORTED"'* ]]; then
      echo "Cluster $cluster changed since it was read. Run again with --dry-run to review the proposed changes." >&2
    else
      echo "Failed to update the authorized networks of cluster $cluster" >&2
    fi
    exit 1
  fi

  operation=$("$python" -c 'import json, sys; print(json.load(sys.stdin)["name"])' <<<"$response")
  gcloud container operations wait "$operation" "${scope[@]}" >/dev/null ||
    record_error "The update of cluster $cluster failed or is still running. If it takes effect later,"
}

save_record() {
  local unsaved="Cluster $cluster was updated, but $record could not be saved. Repair that path, then"
  if [[ -n $remove_cidr ]]; then
    echo "Removed $remove_cidr, which this script authorized from a previous IP"
  fi
  if [[ -n $add_cidr ]]; then
    mv -fT "$new_record" "$record" || record_error "$unsaved"
    echo "Authorized $add_cidr on cluster $cluster"
  else
    rm -f "$record" || record_error "$unsaved"
  fi
}

current_cidr=$(public_cidr)
previous_cidr=
if [[ -f $record ]]; then
  previous_cidr=$(<"$record")
fi

plan=$(network_plan)
if [[ $plan == disabled ]]; then
  if [[ $mode != --dry-run ]]; then
    rm -f "$record"
  fi
  echo "Authorized networks are disabled on cluster $cluster, so no IP address needs to be authorized. Nothing was changed."
  exit 0
fi

{
  read -r add_cidr
  read -r remove_cidr
  read -r request
} <<<"$plan"
if [[ -z $add_cidr && -z $remove_cidr ]]; then
  if [[ $mode != --dry-run && $previous_cidr != "$current_cidr" ]]; then
    rm -f "$record"
  fi
  echo "$current_cidr is already authorized on cluster $cluster"
  exit 0
fi

if [[ $mode == --dry-run ]]; then
  echo "Dry run for cluster $cluster"
  [[ -z $add_cidr ]] || echo "Add $add_cidr"
  [[ -z $remove_cidr ]] || echo "Remove $remove_cidr"
  exit 0
fi

if ! prepare_record; then
  echo "Cannot write the record $record. Cluster $cluster was not changed." >&2
  exit 1
fi
update_cluster
save_record
