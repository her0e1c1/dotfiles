#!/usr/bin/env bash
# Run a command in the gcloud container, in the current directory. Example: run.sh bq version
# From gcp/, it runs the scripts too. Example: run.sh bash scripts/mysql/backup.sh
# GCP_TARGET selects the project and the kubeconfig. Settings saved by an earlier session never do.

set -euo pipefail

# --publish PORT, before the command, makes PORT of the container reach the same port on host
# loopback, for kubectl port-forward. Only a number is accepted, so no other address is published.
publish=()
while [[ ${1:-} == --publish ]]; do
  if [[ ! ${2:-} =~ ^[1-9][0-9]{0,4}$ ]] || ((${2} > 65535)); then
    echo "run.sh: --publish takes a port number from 1 to 65535, not '${2:-}'." >&2
    exit 2
  fi
  publish+=(-p "127.0.0.1:$2:$2")
  shift 2
done

# The container cannot read a kubeconfig path on the host. Stop, rather than use the
# kubeconfig of the target and reach another cluster.
if [[ -n ${KUBECONFIG:-} ]]; then
  echo "run.sh: KUBECONFIG=$KUBECONFIG is set, but the container cannot read it." >&2
  echo "run.sh: unset KUBECONFIG, or pass a file in this directory with --kubeconfig." >&2
  exit 2
fi

# Use the same volumes in every checkout.
unset COMPOSE_PROJECT_NAME COMPOSE_REMOVE_ORPHANS

# The files of this checkout, so that a worktree runs its own Compose files as sql.sh does.
gcp=$(dirname "$0")
env_file=/dev/null
files=(-f "$gcp/compose.yaml")
run=(run --rm -q)
if [[ "${1:-} ${2:-}" == "gcloud auth" ]]; then
  # All targets share the sign-in, and gcloud auth login ends with an error if the project is empty.
  # Show image downloads while the user waits for the sign-in URL.
  if [[ ${3:-} == login || (${3:-} == application-default && ${4:-} == login) ]]; then
    run=(run --rm)
  fi
elif [[ -n ${GCP_TARGET:-} ]]; then
  env_file=$("$gcp/target.sh" "$GCP_TARGET")
  if [[ ! -f $env_file ]]; then
    echo "Missing $env_file. Create it with: gcp add-target $GCP_TARGET --project PROJECT_ID" >&2
    exit 2
  fi
  files+=(-f "$gcp/compose.target.yaml")
  # Compose prefers an exported value over the target file.
  unset GOOGLE_CLOUD_PROJECT ENVIRONMENT DEFAULT_LOCATION CLUSTER_NAME GKE_LOCATION INSTANCE_NAME
  # Exported even when empty, so a line in the target file cannot select another project.
  export CLOUDSDK_CORE_PROJECT="${CLOUDSDK_CORE_PROJECT-}"
elif [[ ${1:-} == kubectl || ${1:-} == k9s ]]; then
  echo "No target is selected, so no cluster is. Choose a target with gcp_use, or pass --kubeconfig." >&2
elif [[ -z ${CLOUDSDK_CORE_PROJECT:-}${CLOUDSDK_ACTIVE_CONFIG_NAME:-} ]]; then
  echo "No target is selected. Choose one with gcp_use, or pass --project." >&2
  # An empty value hides the project that an earlier session saved with 'gcloud config set project'.
  export CLOUDSDK_CORE_PROJECT=
fi

# -p wins even when the target file sets COMPOSE_PROJECT_NAME.
exec docker compose -p dev-gcp --env-file "$env_file" "${files[@]}" \
  "${run[@]}" ${publish[@]+"${publish[@]}"} -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
