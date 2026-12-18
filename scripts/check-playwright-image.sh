#!/usr/bin/env bash
set -euo pipefail

# The image's browsers fit one Playwright version, so a Dependabot npm bump fails here until its PR
# bumps the image tag too.
cd "$(git rev-parse --show-toplevel)/dev/playwright"
locked=$(jq -r '.packages["node_modules/@playwright/test"].version' package-lock.json)
if ! grep -qF "mcr.microsoft.com/playwright:v$locked-" compose.yaml; then
  echo "Set the image in dev/playwright/compose.yaml to mcr.microsoft.com/playwright:v$locked-noble, the locked @playwright/test." >&2
  exit 1
fi
