#!/usr/bin/env bash
set -euo pipefail

script=$(realpath "$0")
gcp=${script%/*}
if [[ $# == 1 && $1 != build ]]; then
  file=$("$gcp/target.sh" "${GCP_TARGET:-}")
  set -- "$1" "$file"
fi

dir=$gcp/target
bin=$dir/bin/target
shopt -s extglob
sources=$(cksum "$dir"/go.mod "$dir"/go.sum "$dir"/!(*_test).go)
if [[ ! -x $bin || ! -f $bin.sources || $(<"$bin.sources") != "$sources" ]]; then
  mise -C "$dir" exec go@1 -- go build -buildvcs=false -o "$bin" . >&2
  printf '%s\n' "$sources" >"$bin.sources"
fi

[[ ${1:-} == build ]] || exec "$bin" "$@"
