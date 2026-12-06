#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"
MACHINE_TYPE="${1:-${MACHINE_TYPE:-}}"

if [[ -z "${MACHINE_TYPE}" ]]; then
  # Default to the current tier so callers can omit the argument without hard-coding an arbitrary machine type.
  MACHINE_TYPE="$(
    gcloud sql instances describe "${instance_name}" \
      --format='value(settings.tier)'
  )"
fi

if [[ -z "${MACHINE_TYPE}" ]]; then
  echo "failed to determine machine type for instance ${instance_name}" >&2
  exit 1
fi

gcloud sql instances patch "${instance_name}" --tier="${MACHINE_TYPE}"
