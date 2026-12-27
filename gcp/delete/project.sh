#!/usr/bin/env bash
set -euo pipefail

source "$(dirname "$0")/guard.sh"
[[ $project =~ ^[a-z][a-z0-9-]{4,28}[a-z0-9]$ ]] || die "The target must specify a project ID."

account=$(gcloud auth list --filter=status:ACTIVE '--format=value(account)')
[[ -n $account ]] || die "No active account. Sign in with gcp login."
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
if ! IFS= read -rp "Type the project ID to continue: " confirmation || [[ $confirmation != "$id" ]]; then
  die "Project ID did not match. Nothing deleted."
fi
if ! IFS= read -rp "Delete project $id? [y/N] " answer || [[ $answer != [yY] ]]; then
  die "Cancelled. Nothing deleted."
fi
exec gcloud projects delete "$id" --account="$account" --quiet
