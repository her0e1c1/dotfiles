#!/usr/bin/env bash
set -euo pipefail

if [[ $1 == update ]]; then
  token=$(gcloud auth print-access-token)
  exec curl -sS --fail-with-body -X PUT --json "$3" -H @- "$2" \
    <<<"Authorization: Bearer $token"
fi

record=$2
[[ $record == "${CLOUDSDK_CONFIG:?}/authorized-cidr/${record##*/}" ]] || exit 2

case $1 in
read)
  if [[ -f $record ]]; then
    cat "$record"
  fi
  ;;
check | save)
  if [[ $1 == save && -z $3 ]]; then
    rm -f "$record"
    exit
  fi
  [[ ! -d $record ]]
  mkdir -p "$(dirname "$record")"
  temp=$(mktemp "$record.XXXXXX")
  trap 'rm -f "$temp"' EXIT
  if [[ $1 == save ]]; then
    printf '%s\n' "$3" >"$temp"
    mv -fT "$temp" "$record"
  fi
  ;;
*) exit 2 ;;
esac
