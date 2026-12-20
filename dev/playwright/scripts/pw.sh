#!/usr/bin/env bash
set -euo pipefail

# Use this checkout even when invoked from the app being tested.
cd "$(dirname "$0")/.."

# The CLI daemon and its browser must survive each command. Keep setup off stdout for --raw.
docker compose --progress quiet up -d dev
if ! docker compose exec -T dev test -x node_modules/.bin/playwright-cli; then
  mise run install >&2
fi
# Let the host user remove screenshots even when the container writes them as root.
mkdir -p -m 700 .playwright-cli
exec docker compose exec -T dev ./node_modules/.bin/playwright-cli "$@"
