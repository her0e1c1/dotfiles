#!/usr/bin/env bash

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
