#!/usr/bin/env bash
set -euo pipefail

machine_type="${1-${MACHINE_TYPE:-}}"
if [[ $# -gt 1 || -z "$machine_type" || "$machine_type" == -* ]]; then
  echo "usage: patch-machine-type.sh [machine-type] (defaults to MACHINE_TYPE, e.g. db-custom-2-7680)" >&2
  exit 2
fi

project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

echo "Changing the tier of $project/$instance_name to $machine_type" >&2
gcloud sql instances patch "$instance_name" --project="$project" --tier="$machine_type"
