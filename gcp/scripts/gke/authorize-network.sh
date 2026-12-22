#!/usr/bin/env bash
set -euo pipefail

if (($# > 1)) || [[ $# == 1 && $1 != --dry-run ]]; then
  echo "Usage: authorize-network.sh [--dry-run]" >&2
  exit 2
fi

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${GKE_LOCATION:?GKE_LOCATION is required}"
: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
: "${CLOUDSDK_CONFIG:?CLOUDSDK_CONFIG is required}"

current_ip="$(curl -fsSL https://api.ipify.org)"

if [[ ! "${current_ip}" =~ ^[0-9]+(\.[0-9]+){3}$ ]]; then
  echo "Failed to detect a valid IPv4 address: ${current_ip}" >&2
  exit 1
fi

current_cidr="${current_ip}/32"
cluster="${CLOUDSDK_CORE_PROJECT}/${GKE_LOCATION}/${CLUSTER_NAME}"
target=("${CLUSTER_NAME}" --project "${CLOUDSDK_CORE_PROJECT}" --location "${GKE_LOCATION}")

# The CIDR this script added last time for this cluster. It lives in the gcloud_config volume
# with the sign-in, so it outlives the container and never leaves a root-owned file in the workspace.
state_file="${CLOUDSDK_CONFIG}/authorized-cidr/${CLOUDSDK_CORE_PROJECT}_${GKE_LOCATION}_${CLUSTER_NAME}"
previous_cidr=""
if [[ -f "${state_file}" ]]; then
  previous_cidr="$(<"${state_file}")"
fi

# Stop when the current list cannot be read, or the update below would drop every CIDR in it.
read_networks() {
  if ! gcloud container clusters describe "${target[@]}" \
    --format='value(masterAuthorizedNetworksConfig.enabled,masterAuthorizedNetworksConfig.cidrBlocks[].cidrBlock)'; then
    echo "Failed to read the authorized networks of cluster ${cluster}" >&2
    return 1
  fi
}
networks="$(read_networks)"
IFS=$'\t' read -r enabled cidr_list <<<"${networks}"

# An update would turn the restriction on and block every address except the current one.
if [[ "${enabled}" != True ]]; then
  # The list no longer holds our CIDR. Forget it so a later run won't remove one that someone else adds.
  [[ ${1:-} == --dry-run ]] || rm -f "${state_file}"
  echo "Authorized networks are disabled on cluster ${cluster}, so no IP address needs to be authorized. Nothing was changed."
  exit 0
fi

IFS=';' read -r -a cidrs <<<"${cidr_list}"

# The update replaces the whole list, so keep the CIDRs other people authorized and drop only
# the one this script added from a previous IP.
kept=()
removed=""
present=""
for cidr in "${cidrs[@]:-}"; do
  [[ -n "${cidr}" ]] || continue
  if [[ "${cidr}" == "${current_cidr}" ]]; then
    present=1
  elif [[ "${cidr}" == "${previous_cidr}" ]]; then
    removed="${cidr}"
    continue
  fi
  kept+=("${cidr}")
done

if [[ -n "${present}" && -z "${removed}" ]]; then
  # Forget a missing CIDR so a later run won't remove it if someone else adds it back.
  if [[ ${1:-} != --dry-run && "${previous_cidr}" != "${current_cidr}" ]]; then
    rm -f "${state_file}"
  fi
  echo "${current_cidr} is already authorized on cluster ${cluster}"
  exit 0
fi

if [[ ${1:-} == --dry-run ]]; then
  echo "Dry run for cluster ${cluster}"
  [[ -n "${present}" ]] || echo "Add ${current_cidr}"
  [[ -z "${removed}" ]] || echo "Remove ${removed}"
  exit 0
fi

[[ -n "${present}" ]] || kept+=("${current_cidr}")

# The update replaces the entire list. Stop if another writer changed it since we read it.
latest_networks="$(read_networks)"
if [[ "${latest_networks}" != "${networks}" ]]; then
  echo "Authorized networks changed on cluster ${cluster}. Run again with --dry-run to review the proposed changes." >&2
  exit 1
fi

gcloud container clusters update "${target[@]}" \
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
  echo "Authorized ${current_cidr} on cluster ${cluster}"
else
  rm -f "${state_file}"
fi
