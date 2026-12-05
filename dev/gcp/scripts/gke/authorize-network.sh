#!/usr/bin/env bash
set -euo pipefail

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${DEFAULT_LOCATION:?DEFAULT_LOCATION is required}"

current_ip="$(curl -fsSL https://api.ipify.org)"

if [[ ! "${current_ip}" =~ ^[0-9]+(\.[0-9]+){3}$ ]]; then
  echo "Failed to detect a valid IPv4 address: ${current_ip}" >&2
  exit 1
fi

current_cidr="${current_ip}/32"

# --master-authorized-networks replaces the whole list, so read the ranges that are already allowed
# and keep them. set -e stops the script before the update when the cluster cannot be read.
config="$(gcloud container clusters describe "${CLUSTER_NAME}" \
  --location "${DEFAULT_LOCATION}" \
  --format 'json(masterAuthorizedNetworksConfig)')"
# jq comes from the dev/gcp image, which installs it for JSON inspection.
existing_cidrs="$(jq -r '.masterAuthorizedNetworksConfig // {}
  | if .enabled then [.cidrBlocks[]?.cidrBlock] else [] end
  | join(",")' <<<"${config}")"

if [[ ",${existing_cidrs}," == *",${current_cidr},"* ]]; then
  echo "${current_cidr} is already authorized on cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION})"
  exit 0
fi

gcloud container clusters update "${CLUSTER_NAME}" \
  --location "${DEFAULT_LOCATION}" \
  --enable-master-authorized-networks \
  --master-authorized-networks "${existing_cidrs:+${existing_cidrs},}${current_cidr}"

echo "Authorized ${current_cidr} on cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION})"
