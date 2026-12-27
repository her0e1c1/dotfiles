#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  cat >"$BATS_TEST_TMPDIR/curl" <<'SH'
#!/bin/bash
echo global >>"$BATS_TEST_TMPDIR/lookups"
[[ $* == "-fsS --max-time 5 https://api.ipify.org" ]] || exit 99
printf %s "${reply-203.0.113.7}"
exit "${result-0}"
SH
  chmod +x "$BATS_TEST_TMPDIR/curl"
}

invoke_ip() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    PATH="$BATS_TEST_TMPDIR"
    my ip "$@"' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

source_address() {
  python3 - <<'PY'
import socket
with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as sock:
    try:
        sock.connect(("192.0.2.1", 80))
        print(sock.getsockname()[0])
    except OSError:
        print("unavailable")
PY
}

@test "my ip labels both addresses and preserves a successful lookup on failure" {
  local address expected=0
  address=$(source_address)
  [[ $address != unavailable ]] || expected=1
  run "-$expected" --separate-stderr invoke_ip
  [[ $output == "Local: $address"$'\nGlobal: 203.0.113.7' ]]
  result=28 run -1 --separate-stderr invoke_ip
  [[ $output == "Local: $address"$'\nGlobal: unavailable' ]]
}

@test "my ip local and global print only the requested address and skip the other lookup" {
  local address
  address=$(source_address)
  if [[ $address == unavailable ]]; then
    run -1 invoke_ip local
    [[ $output == "my ip local: "* ]]
  else
    run -0 invoke_ip local
    [[ $output == "$address" ]]
  fi
  [[ ! -e $BATS_TEST_TMPDIR/lookups ]]
  run -0 invoke_ip global
  [[ $output == 203.0.113.7 ]]
  [[ $(<"$BATS_TEST_TMPDIR/lookups") == global ]]
}

@test "my ip global rejects malformed responses and propagates curl failures" {
  for invalid in 999.1.1.1 ::ffff:203.0.113.7 1.02.3.4; do
    reply=$invalid run -1 invoke_ip global
    [[ $output == *"invalid IPv4 address"* ]]
  done
  result=28 run -28 invoke_ip global
  [[ -z $output ]]
}

@test "my ip global fails when it cannot print a valid address" {
  local code=0
  invoke_ip global 1</dev/null || code=$?
  [[ $code == 1 && $(<"$BATS_TEST_TMPDIR/lookups") == global ]]
}

@test "my ip rejects unknown or extra arguments before any lookup" {
  run -2 invoke_ip other
  [[ $output == 'Error: unknown command "other" for "my ip"'* ]]
  run -2 invoke_ip local global
  [[ ! -e $BATS_TEST_TMPDIR/lookups ]]
}
