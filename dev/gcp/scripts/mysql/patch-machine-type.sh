#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"
machine_type="${1:-${MACHINE_TYPE:?MACHINE_TYPE or the first argument is required, for example db-custom-2-7680}}"

gcloud sql instances patch "${instance_name}" --tier="${machine_type}"
