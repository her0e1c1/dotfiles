#!/usr/bin/env bash

region_for_location() {
  local location=$1
  if [[ $location == *[0-9]-[a-z] ]]; then
    location=${location%-*}
  fi
  printf '%s\n' "$location"
}
