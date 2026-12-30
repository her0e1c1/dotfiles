#!/usr/bin/env bash
set -euo pipefail

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${LOCATION:?LOCATION is required}"
: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"

gcloud container clusters get-credentials "${CLUSTER_NAME}" \
  --project "${CLOUDSDK_CORE_PROJECT}" \
  --location "${LOCATION}"
