#!/usr/bin/env bash
set -euo pipefail

publish=()
if [[ ${1:-} == --publish ]]; then
  publish=(-p "127.0.0.1:$2:$2")
  shift 2
fi

if [[ -n ${KUBECONFIG:-} ]]; then
  echo "run.sh: KUBECONFIG=$KUBECONFIG is set, but the container cannot read it." >&2
  echo "run.sh: unset KUBECONFIG, or pass a file in this directory with --kubeconfig." >&2
  exit 2
fi

unset COMPOSE_PROJECT_NAME COMPOSE_REMOVE_ORPHANS

gcp=$(dirname "$0")
target_env=()
files=(-f "$gcp/compose.yaml")
run=(run --rm -q)
if [[ "${1:-} ${2:-}" == "gcloud auth" ]]; then
  if [[ ${3:-} == login || (${3:-} == application-default && ${4:-} == login) ]]; then
    run=(run --rm)
  fi
elif [[ "${1:-} ${2:-} ${3:-}" == "gcloud projects list" ]]; then
  unset GCP_TARGET
elif [[ -n ${GCP_TARGET:-} ]]; then
  target_env=("$gcp/target-env.sh" "$GCP_TARGET")
  files+=(-f "$gcp/compose.target.yaml")
  export CLOUDSDK_CORE_PROJECT="${CLOUDSDK_CORE_PROJECT-}"
elif [[ ${1:-} == kubectl || ${1:-} == k9s ]]; then
  echo "No target is selected, so no cluster is. Choose a target with gcp_use, or pass --kubeconfig." >&2
elif [[ -z ${CLOUDSDK_CORE_PROJECT:-}${CLOUDSDK_ACTIVE_CONFIG_NAME:-} ]]; then
  echo "No target is selected. Choose one with gcp_use, or pass --project." >&2
  export CLOUDSDK_CORE_PROJECT=
fi

exec ${target_env[@]+"${target_env[@]}"} docker compose -p dev-gcp --env-file /dev/null "${files[@]}" \
  "${run[@]}" ${publish[@]+"${publish[@]}"} -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
