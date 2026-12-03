#!/usr/bin/env bash

# Test the wsl installer on a bare Ubuntu image, like a fresh machine.

set -euo pipefail

repo=$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.." && pwd)

# Mount read-only so the test cannot modify the checkout.
docker run --rm -v "$repo:/src:ro" ubuntu:24.04 bash /src/scripts/ci/installer-in-container.sh
