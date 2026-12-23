#!/usr/bin/env bash
# Host commands mount only the caller's directory. Example: run.sh bq version
set -euo pipefail

# A host kubeconfig cannot be used in the container. Falling back could reach another cluster.
if [[ -n ${KUBECONFIG:-} ]]; then
  echo "run.sh: KUBECONFIG=$KUBECONFIG is set, but the container cannot read it." >&2
  echo "run.sh: unset KUBECONFIG, or pass a file in this directory with --kubeconfig." >&2
  exit 2
fi

if [[ ${1:-} == gcloud && ${2:-} == auth ]]; then
  # All targets share sign-in. An empty project would break gcloud auth login.
  unset GCP_TARGET
elif [[ -z ${GCP_TARGET:-} ]]; then
  if [[ ${1:-} == kubectl || ${1:-} == k9s ]]; then
    echo "No target is selected, so no cluster is. Choose a target with gcloud_projects, or pass --kubeconfig." >&2
  elif [[ -z ${CLOUDSDK_CORE_PROJECT:-}${CLOUDSDK_ACTIVE_CONFIG_NAME:-} ]]; then
    echo "No target is selected. Choose one with gcloud_projects, or pass --project." >&2
    # Hide the project saved by an earlier session.
    export CLOUDSDK_CORE_PROJECT=
  fi
fi

exec "$(dirname "$0")/compose.sh" host run --rm -q -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
