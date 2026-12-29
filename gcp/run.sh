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
env_file=/dev/null
files=(-f "$gcp/compose.yaml")
run=(run --rm -q)
if [[ "${1:-} ${2:-}" == "gcloud auth" ]]; then
  if [[ ${3:-} == login || (${3:-} == application-default && ${4:-} == login) ]]; then
    run=(run --rm)
  fi
elif [[ "${1:-} ${2:-} ${3:-}" == "gcloud projects list" ]]; then
  unset GCP_TARGET
elif [[ -n ${GCP_TARGET:-} ]]; then
  env_file=$("$gcp/target.sh" "$GCP_TARGET")
  if [[ ! -f $env_file ]]; then
    echo "Missing $env_file. Create it with: gcp target add $GCP_TARGET" >&2
    exit 2
  fi
  files+=(-f "$gcp/compose.target.yaml")
  unset GOOGLE_CLOUD_PROJECT DELETE_ENABLED DEFAULT_LOCATION CLUSTER_NAME GKE_LOCATION INSTANCE_NAME BILLING_TABLE
  export CLOUDSDK_CORE_PROJECT="${CLOUDSDK_CORE_PROJECT-}"
elif [[ ${1:-} == kubectl || ${1:-} == k9s ]]; then
  echo "No target is selected, so no cluster is. Choose a target with gcp use, or pass --kubeconfig." >&2
elif [[ -z ${CLOUDSDK_CORE_PROJECT:-}${CLOUDSDK_ACTIVE_CONFIG_NAME:-} ]]; then
  echo "No target is selected. Choose one with gcp use, or pass --project." >&2
  export CLOUDSDK_CORE_PROJECT=
fi
[[ -t 0 && -t 1 && -t 2 ]] || run+=(-T)

docker volume create gcloud_config >/dev/null
docker volume create kube_config >/dev/null
exec docker compose -p gcp --env-file "$env_file" "${files[@]}" \
  "${run[@]}" --name gcp ${publish[@]+"${publish[@]}"} -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
