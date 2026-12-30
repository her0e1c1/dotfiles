#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

.venv/bin/python -m pytest tests/host

deps=$(mktemp -d)
trap 'rm -rf "$deps"' EXIT
uv export --project . --locked --only-group test --no-emit-project |
  uv pip install --target "$deps" --require-hashes --no-deps --only-binary :all: -r -

unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME GCP_TARGET
docker compose -p gcp -f compose.yaml -f tests/compose.scratch.yaml run --rm -q -T \
  -v "$PWD:/workspace/gcp:ro" -v "$deps:/opt/tests:ro" -w /workspace/gcp \
  -e PYTHONPATH=/opt/tests gcloud /usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3 \
  -B -m pytest -p no:cacheprovider tests/container
