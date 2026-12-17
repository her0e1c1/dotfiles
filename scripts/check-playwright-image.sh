#!/usr/bin/env bash
set -euo pipefail

# The Playwright image ships browsers built for one Playwright version, so its tag must match
# @playwright/test in the lockfile. Dependabot bumps only the lockfile, so its PR fails here until
# the same PR bumps the image tag too.
cd "$(git rev-parse --show-toplevel)/dev/playwright"
locked=$(jq -r '.packages["node_modules/@playwright/test"].version' package-lock.json)
image=$(sed -nE 's|^[[:space:]]*image:[[:space:]]*mcr\.microsoft\.com/playwright:v([^-[:space:]]+)-.*|\1|p' compose.yaml)
if [[ $image != "$locked" ]]; then
  echo "dev/playwright/compose.yaml uses the Playwright image for '$image', but package-lock.json locks @playwright/test $locked. Set the image tag to v$locked-noble." >&2
  exit 1
fi
