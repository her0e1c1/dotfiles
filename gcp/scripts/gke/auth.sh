#!/usr/bin/env bash
set -euo pipefail

: "${CLUSTER_NAME:?CLUSTER_NAME is required. Set gke.cluster with gcp edit-target}"
: "${GKE_LOCATION:?GKE_LOCATION is required. Set gke.location with gcp edit-target}"
: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"

gcloud container clusters get-credentials "${CLUSTER_NAME}" \
  --project "${CLOUDSDK_CORE_PROJECT}" \
  --location "${GKE_LOCATION}"
