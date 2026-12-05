#!/usr/bin/env bash
set -euo pipefail

if [[ $# -ne 1 ]]; then
  echo "usage: $0 MACHINE_TYPE (for example db-custom-2-8192)" >&2
  echo "Changing the machine type restarts the instance." >&2
  exit 1
fi

if [[ -z "${CLOUDSQL_CONNECTION_NAME:-}" ]]; then
  echo "CLOUDSQL_CONNECTION_NAME is required" >&2
  exit 1
fi

instance_name="${CLOUDSQL_CONNECTION_NAME##*:}"

gcloud sql instances patch "${instance_name}" --tier="${1}"
