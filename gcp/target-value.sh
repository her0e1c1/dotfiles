#!/usr/bin/env bash

target_value() {
  sed -nE "s/^[[:space:]]*(export[[:space:]]+)?$2[[:space:]]*=[[:space:]]*//p" "$1" | tail -n 1 |
    sed -E "s/[[:space:]]+#.*//; s/[[:space:]]+\$//; s/^\"(.*)\"\$/\\1/; s/^'(.*)'\$/\\1/"
}

region_for_location() {
  local location=$1
  if [[ $location == *[0-9]-[a-z] ]]; then
    location=${location%-*}
  fi
  printf '%s\n' "$location"
}
