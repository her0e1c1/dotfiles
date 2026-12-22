#!/usr/bin/env bash
# Run a command in the gcloud container, in the current directory. Example: run.sh bq version

set -euo pipefail

# Use the same volumes in every checkout. The running services only appear in
# compose.override.yaml, so Compose would otherwise report them as orphans.
unset COMPOSE_PROJECT_NAME COMPOSE_REMOVE_ORPHANS
export COMPOSE_IGNORE_ORPHANS=true

# Load the CLI alone, without either project's .env or the operational services.
exec docker compose --env-file /dev/null -f "$HOME/dotfiles/gcp/compose.yaml" \
  run --rm -q -v "$PWD:$PWD" -w "$PWD" gcloud "$@"
