#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
require_project_account
scope=(--project="$project" --account="$account" --quiet)
network_path="/projects/$project/global/networks/default"

details=$(gcloud compute networks describe default "${scope[@]}" \
  '--format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())')
IFS=$'\t' read -r network auto peerings <<<"$details"
[[ $network == *"$network_path" ]] || die "Could not verify the default network in $project."
echo "Target: $target   Project: $project   Account: $account"
echo "Network: $network"
[[ $auto == True ]] || die "The default network is not in auto mode. Nothing deleted."
[[ -z $peerings ]] || die "The default network has peerings: $peerings. Nothing deleted."
xpn=$(gcloud compute project-info describe "${scope[@]}" '--format=value(xpnProjectStatus)')
[[ $xpn != HOST ]] || die "$project is a Shared VPC host project, so VMs in service projects cannot be checked. Nothing deleted."

instances=$(CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR=false gcloud compute instances list "${scope[@]}" '--flatten=networkInterfaces[]' \
  --filter="networkInterfaces.network~$network_path$" '--format=value(name)')
[[ -z $instances ]] || die "VMs still use the default network: $instances. Nothing deleted."

listing=$(gcloud compute firewall-rules list "${scope[@]}" --filter="network~$network_path$" '--format=value(name)')
rules=()
if [[ -n $listing ]]; then
  mapfile -t rules <<<"$listing"
  for rule in "${rules[@]}"; do
    [[ $rule == default-allow-@(icmp|internal|rdp|ssh) ]] || die "Unexpected firewall rule on the default network: $rule. Nothing deleted."
  done
  echo "Rules are selected by name, including rules you have modified."
fi
echo "Firewall rules: ${rules[*]:-(none)}"
echo "Deleting the default VPC also removes its automatically created subnets."
if [[ $# == 0 ]]; then
  echo "Dry run. Nothing deleted."
  exit
fi

echo "Other dependencies can block VPC deletion. Deleted firewall rules will not be restored."
confirm_project_id
confirm_deletion "the listed firewall rules and default network in $project"
if ((${#rules[@]})); then
  gcloud compute firewall-rules delete "${rules[@]}" "${scope[@]}"
fi
exec gcloud compute networks delete default "${scope[@]}"
