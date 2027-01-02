#!/usr/bin/env bash

set -euo pipefail

CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../my"
export LC_ALL=C
bindir=$HOME/.local/bin
binary=$bindir/my
state=${XDG_STATE_HOME:-$HOME/.local/state}/dotfiles
sources=$(
  cksum go.mod go.sum &&
    find . -type f ! -path './test/*' \( -name '*.go' -o -name '*.bash' \) ! -name '*_test.go' -exec cksum {} + | sort
)

checksums() {
  printf '%s\n' "$sources"
  cksum "$binary"
}

case ${1:-} in
install)
  mkdir -p "$bindir" "$state"
  stage=$(mktemp -d "$bindir/.my.XXXXXXXX")
  trap 'rm -rf "$stage"' EXIT
  GOBIN="$stage" go install -buildvcs=false .
  mv -f "$stage/my" "$bindir/"
  checksums >"$state/my.cksum"
  ;;
check)
  [[ -f $binary && -x $binary ]] && checksums | cmp -s "$state/my.cksum" -
  ;;
*)
  printf 'Usage: my-binary.sh install|check\n' >&2
  exit 2
  ;;
esac
