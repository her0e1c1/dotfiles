#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
require_project_account

details=$(gcloud projects describe "$project" --account="$account" '--format=value(projectId,projectNumber,lifecycleState,name)')
IFS=$'\t' read -r id number state name <<<"$details"
[[ $id == "$project" && $number =~ ^[0-9]+$ && -n $state ]] ||
  die "Could not verify the project for target $target."

echo "Target: $target   Account: $account"
echo "Project ID: $id   Name: ${name:-(unnamed)}   Number: $number   State: $state"
if [[ $# == 0 ]]; then
  echo "Dry run. Nothing deleted."
  exit
fi

[[ $state == ACTIVE ]] || die "Only an active project can be deleted."
echo "This shuts down the entire project immediately. Some resources may be lost before the 30-day recovery period ends."
confirm_project_id
confirm_deletion "project $id"
exec gcloud projects delete "$id" --account="$account" --quiet
