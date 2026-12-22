#!/usr/bin/env bash
# Run a command in the gcloud container, in the current directory. Example: run.sh bq version

set -euo pipefail

# The container cannot see the file that KUBECONFIG names. Stop, or the command would change the
# cluster in the shared kubeconfig instead.
if [[ -n ${KUBECONFIG:-} && ${1:-} =~ ^(kubectl|k9s)$ ]]; then
  echo "$1 cannot read KUBECONFIG=$KUBECONFIG. Unset KUBECONFIG to use the shared kubeconfig." \
    "For another file, also pass --kubeconfig with a path in the current directory." >&2
  exit 1
fi

# Use the same volumes in every checkout. The running services only appear in
# compose.sql.yaml, so Compose would otherwise report them as orphans.
unset COMPOSE_PROJECT_NAME COMPOSE_REMOVE_ORPHANS
export COMPOSE_IGNORE_ORPHANS=true

# Load the CLI alone, without either project's .env or the operational services.
exec docker compose --env-file /dev/null -f "$HOME/dotfiles/gcp/compose.yaml" \
  run --rm -q -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
