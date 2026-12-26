#!/usr/bin/env bash
# Run a command in the gcloud container, in the current directory. Example: run.sh bq version
# It mounts the Git work tree of the current directory, or the directory alone outside one.
# From gcp/, it runs the scripts too. Example: run.sh bash scripts/mysql/backup.sh
# GCP_TARGET selects the project and the kubeconfig. Settings saved by an earlier session never do.

set -euo pipefail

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

# Mount the top level of the Git work tree, so that a command reads files such as the ../base of a
# Kustomize overlay. The target files hold passwords, so never mount a work tree that contains them,
# such as a home directory under Git. Mount the current directory alone instead.
root=$PWD dir=$PWD
top=$(git rev-parse --show-toplevel 2>/dev/null) || top=
targets=$(cd ~/.config/gcp 2>/dev/null && pwd -P) || targets=~/.config/gcp
if [[ -n $top && $targets/ != "$top"/* ]]; then
  # git resolves links, such as /tmp to /private/tmp on macOS. Mount the ancestor of $PWD that resolves
  # to the top level, so that an absolute path under $PWD works in the container too.
  until [[ -z $root || $(cd -- "$root" && pwd -P) == "$top" ]]; do root=${root%/*}; done
  # A link from outside the work tree leads here, so use the resolved paths.
  [[ -n $root ]] || root=$top dir=$(pwd -P)
fi

# -p wins even when the target file sets COMPOSE_PROJECT_NAME.
exec docker compose -p dev-gcp --env-file "$env_file" "${files[@]}" \
  "${run[@]}" -v "$root:$root" -w "$dir" gcloud "$@"
