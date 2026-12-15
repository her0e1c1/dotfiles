#!/usr/bin/env bash
set -euo pipefail

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${DEFAULT_LOCATION:?DEFAULT_LOCATION is required}"
: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
: "${CLOUDSDK_CONFIG:?CLOUDSDK_CONFIG is required}"

current_ip="$(curl -fsSL https://api.ipify.org)"

if [[ ! "${current_ip}" =~ ^[0-9]+(\.[0-9]+){3}$ ]]; then
  echo "Failed to detect a valid IPv4 address: ${current_ip}" >&2
  exit 1
fi

current_cidr="${current_ip}/32"

# The CIDR this script added last time for this cluster. It lives in the gcloud_config volume
# with the sign-in, so it outlives the container and never leaves a root-owned file in the workspace.
state_file="${CLOUDSDK_CONFIG}/authorized-cidr/${CLOUDSDK_CORE_PROJECT}_${DEFAULT_LOCATION}_${CLUSTER_NAME}"
previous_cidr="$(cat "${state_file}" 2>/dev/null || true)"

# Stop when the current list cannot be read, or the update below would drop every CIDR in it.
if ! networks="$(
  gcloud container clusters describe "${CLUSTER_NAME}" \
    --location "${DEFAULT_LOCATION}" \
    --format='value(masterAuthorizedNetworksConfig.cidrBlocks[].cidrBlock)'
)"; then
  echo "Failed to read the authorized networks of cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION}); not updating them" >&2
  exit 1
fi
IFS=';' read -r -a cidrs <<<"${networks}"

# The update replaces the whole list, so keep the CIDRs other people authorized and drop only
# the one this script added from a previous IP.
kept=()
removed=""
present=""
for cidr in "${cidrs[@]}"; do
  if [[ "${cidr}" == "${current_cidr}" ]]; then
    present=1
  elif [[ "${cidr}" == "${previous_cidr}" ]]; then
    removed="${cidr}"
    continue
  fi
  kept+=("${cidr}")
done

if [[ -n "${present}" && -z "${removed}" ]]; then
  echo "${current_cidr} is already authorized on cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION})"
  exit 0
fi

[[ -n "${present}" ]] || kept+=("${current_cidr}")

gcloud container clusters update "${CLUSTER_NAME}" \
  --location "${DEFAULT_LOCATION}" \
  --enable-master-authorized-networks \
  --master-authorized-networks "$(
    IFS=,
    echo "${kept[*]}"
  )"

if [[ -n "${removed}" ]]; then
  echo "Removed ${removed}, which this script authorized from a previous IP"
fi

# Record the CIDR only when this run added it, so a later run never removes a CIDR someone else added.
if [[ -z "${present}" ]]; then
  mkdir -p "$(dirname "${state_file}")"
  echo "${current_cidr}" >"${state_file}"
  echo "Authorized ${current_cidr} on cluster ${CLUSTER_NAME} (${DEFAULT_LOCATION})"
else
  rm -f "${state_file}"
fi
