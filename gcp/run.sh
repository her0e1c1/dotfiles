#!/usr/bin/env bash
# Run a command in the gcloud container, in the current directory. Example: run.sh bq version

set -euo pipefail

# The container cannot read a kubeconfig path on the host. Stop, rather than use the shared
# kubeconfig and reach another cluster.
if [[ -n ${KUBECONFIG:-} ]]; then
  echo "run.sh: KUBECONFIG=$KUBECONFIG is set, but the container cannot read it." >&2
  echo "run.sh: unset KUBECONFIG, or pass a file in this directory with --kubeconfig." >&2
  exit 2
fi

# Use the same volumes in every checkout. The running services only appear in
# compose.sql.yaml, so Compose would otherwise report them as orphans.
unset COMPOSE_PROJECT_NAME COMPOSE_REMOVE_ORPHANS
export COMPOSE_IGNORE_ORPHANS=true

# Load the CLI alone, without either project's .env or the operational services.
exec docker compose --env-file /dev/null -f "$HOME/dotfiles/gcp/compose.yaml" \
  run --rm -q -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
