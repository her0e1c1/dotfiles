#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../../gcp"

bats=$(mise which bats)
"$bats" --filter-tags host ../test/gcp

unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
docker compose -p gcp -f compose.yaml -f ../test/gcp/compose.scratch.yaml run --rm -q -T --name gcp \
  -v "$PWD:/workspace/gcp:ro" -v "$PWD/../test/gcp:/workspace/test/gcp:ro" \
  -v "${bats%/bin/bats}:/opt/bats:ro" -w /workspace/gcp \
  gcloud /opt/bats/bin/bats --filter-tags '!host' ../test/gcp
