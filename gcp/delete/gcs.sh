#!/usr/bin/env bash
set -euo pipefail

# The Cloud CLI image bundles Python for gcloud but does not put it on PATH.
python=$(gcloud info --format='value(basic.python_location)' </dev/null)
exec "$python" -I delete/gcs.py "$@"
