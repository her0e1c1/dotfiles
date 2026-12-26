#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

invoke_ip() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    _my_ip_local() {
      echo local >>"$BATS_TEST_TMPDIR/lookups"
      [[ -z $offline ]] || return 1
      echo 192.0.2.42
    }
    curl() {
      echo global >>"$BATS_TEST_TMPDIR/lookups"
      [[ $* == "-fsS --max-time 5 https://api.ipify.org" ]] || return 99
      printf %s "${reply-203.0.113.7}"
      return "${result-0}"
    }
    my ip "$@"' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "my ip labels both addresses and preserves a successful lookup on failure" {
  run -0 invoke_ip
  [[ $output == $'Local: 192.0.2.42\nGlobal: 203.0.113.7' ]]
  result=28 run -1 invoke_ip
  [[ $output == $'Local: 192.0.2.42\nGlobal: unavailable' ]]
  offline=1 run -1 invoke_ip
  [[ $output == $'Local: unavailable\nGlobal: 203.0.113.7' ]]
}

@test "my ip local and global print only the requested address and skip the other lookup" {
  run -0 invoke_ip local
  [[ $output == 192.0.2.42 ]]
  run -0 invoke_ip global
  [[ $output == 203.0.113.7 ]]
  [[ $(<"$BATS_TEST_TMPDIR/lookups") == $'local\nglobal' ]]
}

@test "my ip global rejects malformed responses and propagates curl failures" {
  reply=999.1.1.1 run -1 invoke_ip global
  [[ $output == *"invalid IPv4 address"* ]]
  result=28 run -28 invoke_ip global
  [[ -z $output ]]
}

@test "my ip rejects unknown or extra arguments before any lookup" {
  run -2 invoke_ip other
  [[ $output == "Usage: my ip [local|global]" ]]
  run -2 invoke_ip local global
  [[ ! -e $BATS_TEST_TMPDIR/lookups ]]
}
