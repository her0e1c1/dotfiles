#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export info='{"ip":"203.0.113.7","hostname":"host.example","country":"JP","region":"Tokyo",
    "city":"Shinjuku","org":"AS64500 Example","timezone":"Asia/Tokyo","extra":{"code":42}}'
  export global_request="-fsS --max-time 5 https://api.ipify.org"
  self_request="-fsS --max-time 5 -4 https://ipinfo.io/json"
  cat >"$BATS_TEST_TMPDIR/curl" <<'SH'
#!/bin/bash
echo "$*" >>"$BATS_TEST_TMPDIR/lookups"
if [[ $* == "$global_request" ]]; then
  printf %s "${reply-203.0.113.7}"
  exit "${result-0}"
fi
printf %s "$info"
exit "${info_status-0}"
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

@test "my ip shows both addresses and details with one IPinfo request" {
  local address expected=0
  address=$(source_address)
  [[ $address != unavailable ]] || expected=1
  run "-$expected" --separate-stderr invoke_ip
  [[ $output == "Local:     $address
Global:    203.0.113.7
Hostname:  host.example
Country:   JP
Region:    Tokyo
City:      Shinjuku
Org:       AS64500 Example
Timezone:  Asia/Tokyo" ]]
  [[ $(<"$BATS_TEST_TMPDIR/lookups") == "$self_request" ]]
  run "-$expected" --separate-stderr invoke_ip --json
  jq -e --arg address "$address" --argjson info "$info" '
    . == ($info + {local_ip: (if $address == "unavailable" then null else $address end)})' <<<"$output"
}

@test "my ip falls back to ipify only for the current address and reports partial failure" {
  local address
  address=$(source_address)
  info_status=28 run -1 --separate-stderr invoke_ip
  [[ $output == "Local:     $address"$'\nGlobal:    203.0.113.7' ]]
  [[ $(<"$BATS_TEST_TMPDIR/lookups") == "$self_request"$'\n'"$global_request" ]]
  info='{"ip":"invalid"}' run -1 --separate-stderr invoke_ip --json
  jq -e '.ip == "203.0.113.7" and has("local_ip")' <<<"$output"
  info_status=28 result=28 run -1 --separate-stderr invoke_ip
  [[ $output == "Local:     $address"$'\nGlobal:    unavailable' ]]
  info_status=28 result=28 run -1 --separate-stderr invoke_ip --json
  jq -e 'has("ip") and .ip == null and has("local_ip")' <<<"$output"
}

@test "my ip accepts an IPv4 or IPv6 address and omits missing or empty details" {
  info='{"ip":"198.51.100.9","city":"","country":"JP"}' run -0 invoke_ip 198.51.100.9
  [[ $output == $'IP:        198.51.100.9\nCountry:   JP' ]]
  export info='{"ip":"2001:db8::1","extra":{"code":42}}'
  run -0 invoke_ip 2001:db8::1 --json
  jq -e --argjson info "$info" '. == $info' <<<"$output"
  [[ $(<"$BATS_TEST_TMPDIR/lookups") == "-fsS --max-time 5 https://ipinfo.io/198.51.100.9/json
-fsS --max-time 5 https://ipinfo.io/2001:db8::1/json" ]]
}

@test "my ip escapes terminal controls in labels and preserves the original JSON values" {
  export info='{"ip":"203.0.113.7","org":"Example\n\u001b[2J"}'
  run -0 invoke_ip 203.0.113.7
  [[ $output == $'IP:        203.0.113.7\n''Org:       "Example\n\x1b[2J"' ]]
  run -0 invoke_ip 203.0.113.7 --json
  jq -e --argjson info "$info" '. == $info' <<<"$output"
}

@test "my ip with an explicit address fails without stdout or fallback on bad IPinfo responses" {
  local invalid
  for invalid in 'not json' '{}' '{"ip":"203.0.113.8"}'; do
    info=$invalid run -1 --separate-stderr invoke_ip 203.0.113.7
    [[ -z $output && -n $stderr ]]
  done
  info_status=28 run -28 --separate-stderr invoke_ip --json 203.0.113.7
  [[ -z $output ]]
  [[ $(<"$BATS_TEST_TMPDIR/lookups") != *ipify* ]]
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
  [[ $(<"$BATS_TEST_TMPDIR/lookups") == "$global_request" ]]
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
  [[ $code == 1 && $(<"$BATS_TEST_TMPDIR/lookups") == "$global_request" ]]
}

@test "my ip rejects unknown or extra arguments before any lookup" {
  run -2 invoke_ip other
  run -2 invoke_ip fe80::1%en0
  run -2 invoke_ip 203.0.113.7 203.0.113.8
  run -2 invoke_ip local global
  [[ ! -e $BATS_TEST_TMPDIR/lookups ]]
}

@test "the shell profile no longer defines ip_info" {
  run -0 bash -c 'source "$0" && ! declare -F ip_info' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile"
}
