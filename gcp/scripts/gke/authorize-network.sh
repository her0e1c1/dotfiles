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

added_cidr_file="${CLOUDSDK_CONFIG}/authorized-cidr/${CLOUDSDK_CORE_PROJECT}_${GKE_LOCATION}_${CLUSTER_NAME}"
previous_cidr=""
if [[ -f "${added_cidr_file}" ]]; then
  previous_cidr="$(<"${added_cidr_file}")"
fi

if ! cluster_json="$(gcloud container clusters describe "${target[@]}" \
  --format='json(etag,controlPlaneEndpointsConfig.ipEndpointsConfig.authorizedNetworksConfig)')"; then
  echo "Failed to read the authorized networks of cluster ${cluster}" >&2
  exit 1
fi

# The update replaces the whole list, so keep the entries other people added, with their names, and
# drop only the CIDR this script added from a previous IP. The Google Cloud CLI image has Perl but no jq.
plan="$(perl -MJSON::PP -0777 -e '
  my ($current, $previous) = @ARGV;
  my $cluster = decode_json(<STDIN>);
  my $networks = $cluster->{controlPlaneEndpointsConfig}{ipEndpointsConfig}{authorizedNetworksConfig} // {};
  my @blocks = @{$networks->{cidrBlocks} // []};
  my ($present) = grep { $_->{cidrBlock} eq $current } @blocks;
  my ($removed) = grep { $_->{cidrBlock} eq $previous && $previous ne $current } @blocks;
  @blocks = grep { $_->{cidrBlock} ne $previous } @blocks if $removed;
  push @blocks, { cidrBlock => $current } unless $present;
  $networks->{cidrBlocks} = \@blocks;
  my $update = {
    etag => $cluster->{etag} // die("The cluster has no etag\n"),
    desiredControlPlaneEndpointsConfig => { ipEndpointsConfig => { authorizedNetworksConfig => $networks } },
  };
  print join("\n", $networks->{enabled} ? 1 : "", $present ? 1 : "", $removed ? $previous : "", encode_json({ update => $update })), "\n";
' "${current_cidr}" "${previous_cidr}" <<<"${cluster_json}")"
{
  read -r enabled
  read -r present
  read -r removed
  read -r request
} <<<"${plan}"

if [[ -z "${enabled}" ]]; then
  [[ ${1:-} == --dry-run ]] || rm -f "${added_cidr_file}"
  echo "Authorized networks are disabled on cluster ${cluster}, so no IP address needs to be authorized. Nothing was changed."
  exit 0
fi

if [[ -n "${present}" && -z "${removed}" ]]; then
  if [[ ${1:-} != --dry-run && "${previous_cidr}" != "${current_cidr}" ]]; then
    rm -f "${added_cidr_file}"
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

if ! { [[ ! -d "${added_cidr_file}" ]] && mkdir -p "$(dirname "${added_cidr_file}")" &&
  new_record="$(mktemp "${added_cidr_file}.XXXXXX")" && echo "${current_cidr}" >"${new_record}"; }; then
  echo "Cannot write the record ${added_cidr_file}. Cluster ${cluster} was not changed." >&2
  exit 1
fi
trap 'rm -f "${new_record}"' EXIT

# gcloud container clusters update takes only CIDRs and erases every display name, so call the API.
# It rejects the update if the cluster changed since its etag was read.
# The token goes to curl on standard input, because other processes can read the arguments.
token="$(gcloud auth print-access-token)"
if ! response="$(curl -sS --fail-with-body -X PUT --json "${request}" -H @- \
  "https://container.googleapis.com/v1/projects/${CLOUDSDK_CORE_PROJECT}/locations/${GKE_LOCATION}/clusters/${CLUSTER_NAME}" \
  <<<"Authorization: Bearer ${token}")"; then
  echo "${response}" >&2
  if [[ "${response}" == *'"ABORTED"'* ]]; then
    echo "Cluster ${cluster} changed since it was read. Run again with --dry-run to review the proposed changes." >&2
  else
    echo "Failed to update the authorized networks of cluster ${cluster}" >&2
  fi
  exit 1
fi

stop_with_wrong_record() {
  local command="echo ${current_cidr} >${added_cidr_file}"
  [[ -z "${present}" ]] || command="rm -f ${added_cidr_file}"
  echo "$1 correct the record in \`gcp dev\`: ${command}" >&2
  exit 1
}

operation="$(perl -MJSON::PP -0777 -ne 'print decode_json($_)->{name}' <<<"${response}")"
gcloud container operations wait "${operation}" --project "${CLOUDSDK_CORE_PROJECT}" --location "${GKE_LOCATION}" >/dev/null ||
  stop_with_wrong_record "The update of cluster ${cluster} failed or is still running. If it takes effect later,"

if [[ -n "${removed}" ]]; then
  echo "Removed ${removed}, which this script authorized from a previous IP"
fi

unsaved="Cluster ${cluster} was updated, but ${added_cidr_file} could not be saved. Repair that path, then"
if [[ -z "${present}" ]]; then
  mv -fT "${new_record}" "${added_cidr_file}" || stop_with_wrong_record "${unsaved}"
  echo "Authorized ${current_cidr} on cluster ${cluster}"
else
  rm -f "${added_cidr_file}" || stop_with_wrong_record "${unsaved}"
fi
