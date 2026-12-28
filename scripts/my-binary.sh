#!/usr/bin/env bash

set -euo pipefail

CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../my"
export LC_ALL=C
shopt -s extglob
sources=$(cksum go.mod go.sum ./!(*_test).go ./*.bash)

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
