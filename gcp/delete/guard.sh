#!/usr/bin/env bash

die() {
  echo "$1" >&2
  exit 1
}

require_project_account() {
  [[ $project =~ ^[a-z][a-z0-9-]{4,28}[a-z0-9]$ ]] || die "The target must specify a project ID."
  account=$(gcloud auth list --filter=status:ACTIVE '--format=value(account)')
  [[ -n $account ]] || die "No active account. Sign in with gcp login."
}

confirm_project_id() {
  local confirmation
  if ! IFS= read -rp "Type the project ID to continue: " confirmation || [[ $confirmation != "$project" ]]; then
    die "Project ID did not match. Nothing deleted."
  fi
}

confirm_deletion() {
  local answer
  if ! IFS= read -rp "Delete $1? [y/N] " answer || [[ $answer != [yY] ]]; then
    die "Cancelled. Nothing deleted."
  fi
}

target=${GCP_TARGET:?No target selected.}
project=${CLOUDSDK_CORE_PROJECT:?The target has no project ID.}
[[ ${DELETE_ENABLED:-} == ON ]] ||
  die "Deletion is disabled for $target ($project). To preview or delete, set DELETE_ENABLED=ON with 'gcp edit-target $target'."

if (($#)); then
  [[ $# == 1 && $1 == --execute ]] || die "Expected only the optional --execute flag."
  [[ $target == @(dev|stg|staging) ]] || die "--execute requires a target named dev, stg or staging."
  [[ -t 0 && -t 1 ]] || die "--execute requires an interactive terminal."
fi
