#!/usr/bin/env bash

# Build the my command of this checkout, or check that its binary matches the Go sources.
# mise run sync pulls before it builds, so a failed build leaves an old binary under new sources.
#
# Usage: my-binary.sh build|check

set -euo pipefail

CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../my"
# Sort *.go in the same order for every caller.
export LC_ALL=C
# A commit would miss local edits. Neither command reads Git, because the installer tests copy the
# checkout into a container without its Git worktree. Tests are not part of the binary.
shopt -s extglob
sources=$(cksum go.mod go.sum ./!(*_test).go)

case ${1:-} in
build)
  go build -buildvcs=false -o bin/my .
  # Written last, so a failed build keeps the checksums of the binary that it left.
  printf '%s\n' "$sources" >bin/my.sources
  ;;
check)
  [[ -x bin/my ]] && cmp -s bin/my.sources - <<<"$sources"
  ;;
*)
  printf 'Usage: my-binary.sh build|check\n' >&2
  exit 2
  ;;
esac
