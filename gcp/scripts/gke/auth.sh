#!/usr/bin/env bash
set -euo pipefail

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${GKE_LOCATION:?GKE_LOCATION is required}"
: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"

gcloud container clusters get-credentials "${CLUSTER_NAME}" \
  --project "${CLOUDSDK_CORE_PROJECT}" \
  --location "${GKE_LOCATION}"
