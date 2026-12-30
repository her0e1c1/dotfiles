#!/usr/bin/env bash
set -euo pipefail

root=$(cd -P -- "${0%/*}/.." && pwd)
run=(run --rm)
quiet=true
if [[ ${0##*/} == gcloud.sh ]]; then
  if [[ ${1-} == -p ]]; then
    run+=(-p "$2")
    shift 2
  fi
else
  set -- "${0##*/}" "$@"
fi

if [[ -n ${KUBECONFIG-} ]]; then
  echo "KUBECONFIG=$KUBECONFIG is set, but the container cannot read it." >&2
  echo "Unset KUBECONFIG, or pass a file in this directory with --kubeconfig." >&2
  exit 2
fi

unset COMPOSE_PROJECT_NAME COMPOSE_REMOVE_ORPHANS
unset GOOGLE_CLOUD_PROJECT DELETE_ENABLED LOCATION CLUSTER_NAME INSTANCE_NAME BILLING_TABLE
env_file=/dev/null
if [[ $1 == gcloud && ${2-} == auth ]]; then
  if [[ ${3-} == login || (${3-} == application-default && ${4-} == login) ]]; then
    quiet=false
  fi
elif [[ $1 == gcloud && ${2-} == projects && ${3-} == list ]]; then
  unset GCP_TARGET
elif [[ -n ${GCP_TARGET-} ]]; then
  if [[ ! $GCP_TARGET =~ ^[a-z0-9][a-z0-9_-]*$ ]]; then
    echo "A target needs a name like dev (lowercase letters, digits, '-' and '_', starting with a letter or digit)." >&2
    echo "Choose the target to use with gcp use or GCP_TARGET. 'gcp target add' adds one." >&2
    exit 2
  fi
  env_file=$HOME/.config/gcp/$GCP_TARGET.env
  if [[ ! -f $env_file ]]; then
    echo "Missing $env_file. Create it with: gcp target add $GCP_TARGET" >&2
    exit 2
  fi
  if [[ -z ${CLOUDSDK_CORE_PROJECT-} ]]; then
    CLOUDSDK_CORE_PROJECT=$(
      LC_ALL=C sed -nE \
        -e '/^[[:space:]]*(export[[:space:]]+)?GOOGLE_CLOUD_PROJECT[[:space:]]*=[[:space:]]*/!d' \
        -e 's///' \
        -e 's/[[:space:]]+#.*//' \
        -e 's/[[:space:]]+$//' \
        -e "s/^(\"(.*)\"|'(.*)')$/\\2\\3/" \
        -e p "$env_file" | tail -n 1
    )
  fi
  if [[ -z $CLOUDSDK_CORE_PROJECT ]]; then
    echo "GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit" >&2
    exit 2
  fi
  export CLOUDSDK_CORE_PROJECT
elif [[ $1 == kubectl || $1 == k9s ]]; then
  echo "No target is selected, so no cluster is. Choose a target with gcp use, or pass --kubeconfig." >&2
elif [[ -z ${CLOUDSDK_CORE_PROJECT-} && -z ${CLOUDSDK_ACTIVE_CONFIG_NAME-} ]]; then
  echo "No target is selected. Choose one with gcp use, or pass --project." >&2
  export CLOUDSDK_CORE_PROJECT=
fi

if $quiet; then
  run+=(-q)
fi
if [[ ! -t 0 || ! -t 1 || ! -t 2 ]]; then
  run+=(-T)
fi
exec docker compose -p gcp --env-file "$env_file" -f "$root/compose.yaml" \
  "${run[@]}" -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
