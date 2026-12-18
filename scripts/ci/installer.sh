#!/usr/bin/env bash

# Test the wsl installer on a bare Ubuntu image, like a fresh machine.

set -euo pipefail

repo=$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.." && pwd)
# A worktree's .git file points into this directory, which bootstrap.sh reads the origin from.
git_dir=$(git -C "$repo" rev-parse --path-format=absolute --git-common-dir)

# Mount read-only so the test cannot modify the checkout.
docker run --rm -v "$repo:/src:ro" -v "$git_dir:$git_dir:ro" ubuntu:24.04 \
  bash /src/scripts/ci/installer-in-container.sh
