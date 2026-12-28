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

discard_typed_ahead_input() {
  while IFS= read -rsn1 -t 0.1; do
    :
  done
}

confirm_project_id() {
  local confirmation
  discard_typed_ahead_input
  if ! IFS= read -rp "Type the project ID to continue: " confirmation || [[ $confirmation != "$project" ]]; then
    die "Project ID did not match. Nothing deleted."
  fi
}

confirm_deletion() {
  local answer
  discard_typed_ahead_input
  if ! IFS= read -rp "Delete $1? [y/N] " answer || [[ $answer != [yY] ]]; then
    die "Cancelled. Nothing deleted."
  fi
}

start_batch() {
  local details id
  require_project_account
  scope=(--project="$project" --account="$account" --quiet)
  details=$(gcloud projects describe "$project" "${scope[@]}" '--format=value(projectId,projectNumber)')
  IFS=$'\t' read -r id project_number <<<"$details"
  [[ $id == "$project" && $project_number =~ ^[0-9]+$ ]] ||
    die "Could not verify the project for target $target."
  echo "Target: $target   Project: $project   Account: $account"
}

list_all_locations() (
  local product=$1 format=$2 diagnostics status=0
  shift 2
  diagnostics=$(mktemp) || exit 1
  trap 'rm -f "$diagnostics"' EXIT
  CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS=never gcloud "$@" --verbosity=warning "${scope[@]}" "--format=$format" 2>"$diagnostics" || status=$?
  cat "$diagnostics" >&2
  ((status == 0)) || exit "$status"
  if grep -q '^WARNING:' "$diagnostics"; then
    die "Could not list every $product location. Nothing deleted."
  fi
)

validate_resource() {
  local name=$1 collection=$2 id=${1##*/} pattern
  case ${collection##*/} in
  secrets) pattern='^[a-zA-Z0-9_-]+$' ;;
  subscriptions | topics) pattern='^[a-zA-Z][a-zA-Z0-9._~%+-]*$' ;;
  repositories) pattern='^[a-z0-9][a-z0-9._-]*$' ;;
  *) die "Unknown resource collection: $collection" ;;
  esac
  [[ ($name == "projects/$project/$collection/$id" || $name == "projects/$project_number/$collection/$id") &&
    $id =~ $pattern ]] ||
    die "Unexpected resource in $collection for $project: $name. Nothing deleted."
}

confirm_batch() {
  if [[ $1 == 0 ]]; then
    echo "Nothing to delete."
    exit 0
  fi
  if [[ ${3:-} != --execute ]]; then
    echo "Dry run. Nothing deleted."
    exit 0
  fi
  echo "Deletion stops at the first failure. Items already deleted will not be restored."
  confirm_deletion "$2 in $project"
}

target=${GCP_TARGET:?No target selected.}
project=${CLOUDSDK_CORE_PROJECT:?The target has no project ID.}
[[ ${DELETE_ENABLED:-} == ON ]] ||
  die "Deletion is disabled for $target ($project). To preview or delete, set DELETE_ENABLED=ON with 'gcp target edit $target'."

if (($#)); then
  [[ $# == 1 && $1 == --execute ]] || die "Expected only the optional --execute flag."
  [[ -t 0 && -t 1 ]] || die "--execute requires an interactive terminal."
fi
