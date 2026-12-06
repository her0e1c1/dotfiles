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

# The update replaces the whole list, so keep the CIDRs other people already authorized.
IFS=';' read -r -a cidrs <<<"$(
  gcloud container clusters describe "${CLUSTER_NAME}" \
    --location "${DEFAULT_LOCATION}" \
    --format='value(masterAuthorizedNetworksConfig.cidrBlocks[].cidrBlock)'
)"

for cidr in "${cidrs[@]}"; do
  if [[ "${cidr}" == "${current_cidr}" ]]; then
    echo "${current_cidr} is already authorized on cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION})"
    exit 0
  fi
done

cidrs+=("${current_cidr}")

gcloud container clusters update "${CLUSTER_NAME}" \
  --location "${DEFAULT_LOCATION}" \
  --enable-master-authorized-networks \
  --master-authorized-networks "$(
    IFS=,
    echo "${cidrs[*]}"
  )"

echo "Authorized ${current_cidr} on cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION})"
