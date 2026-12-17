#!/usr/bin/env bash
set -euo pipefail

: "${CLUSTER_NAME:?CLUSTER_NAME is required}"
: "${GKE_LOCATION:?GKE_LOCATION is required}"

gcloud container clusters get-credentials "${CLUSTER_NAME}" \
  --location "${GKE_LOCATION}"
