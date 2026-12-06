#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"
if [[ $# -gt 0 && "${1}" != -* ]]; then
  instance_name="${1}"
  shift
fi

gcloud sql instances describe "${instance_name}" "$@"
