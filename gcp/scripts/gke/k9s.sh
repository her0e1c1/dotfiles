#!/usr/bin/env bash
set -euo pipefail

: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
: "${GKE_LOCATION:?GKE_LOCATION is required}"
: "${CLUSTER_NAME:?CLUSTER_NAME is required}"

# get-credentials uses this name for both regional and zonal clusters.
# Never let a change to the shared current context redirect this session.
context="gke_${CLOUDSDK_CORE_PROJECT}_${GKE_LOCATION}_${CLUSTER_NAME}"
if ! kubectl config get-contexts "$context" -o name >/dev/null; then
  echo "Missing context $context. Run 'mise run gke' first." >&2
  exit 1
fi
echo "Opening k9s on $CLOUDSDK_CORE_PROJECT/$GKE_LOCATION/$CLUSTER_NAME" >&2
exec k9s --context "$context"
