#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  cd -- "$BATS_TEST_TMPDIR" || return
  export PATH="$PWD:$PATH" HOME="$PWD"
  cat >ssh <<'SH'
#!/bin/bash
[[ -z $before_ready ]] || exit "$before_ready"
echo ready
for ((i=0; i<300; i++)); do
  if [[ (-z $hold && $(<messages) == *"Ctrl-C to stop"*) || (-n $hold && -e release) ]]; then
    [[ ! -e manual ]] || cp manual saved
    if [[ -n $interrupt ]]; then
      kill -INT "$PPID"
      exec sleep 3
    fi
    exit "${after_ready:-0}"
  fi
  sleep 0.01
done
exit 99
SH
  cat >networksetup <<'SH'
#!/bin/bash
[[ $1 == -getsocksfirewallproxy && $2 == "${service:-Wi-Fi}" ]] || exit 99
cat saved
SH
  cat >sudo <<'SH'
#!/bin/bash
[[ $1 == networksetup && $3 == "${service:-Wi-Fi}" ]] || exit 99
echo "$2 $3 $4${5:+ $5}" >>changes
[[ $4 != "$fail" ]] || exit 6
if [[ $2 == -setsocksfirewallproxy ]]; then
  printf 'Enabled: Yes\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: 0\n' "$4" "$5" >saved
else
  sed '1s/Yes/No/' saved >disabled && mv disabled saved
fi
if [[ $4 == 127.0.0.1 && -n $partial ]]; then
  if [[ $partial == signal ]]; then
    kill -TERM "$PPID"
    exec sleep 3
  fi
  exit 7
fi
SH
  chmod +x ssh networksetup sudo
  settings Yes proxy.example 1080 >saved
}

system_proxy() {
  "$my" proxy bastion --system "$@" 2>messages
}

settings() {
  printf 'Enabled: %s\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: %s\n' "$1" "$2" "$3" "${4:-0}"
}

@test "system switches Wi-Fi only after SSH is ready and restores it on disconnect" {
  before_ready=255 run -255 system_proxy
  [[ ! -e changes ]]
  after_ready=255 run -255 system_proxy
  diff -u - changes <<'EOF'
-setsocksfirewallproxy Wi-Fi 127.0.0.1 9999
-setsocksfirewallproxy Wi-Fi proxy.example 1080
EOF
}

@test "system restores a disabled proxy on the selected service" {
  settings No proxy.example 1080 >saved
  service='USB LAN' run -0 system_proxy --service 'USB LAN' --port 8123
  diff -u - changes <<'EOF'
-setsocksfirewallproxy USB LAN 127.0.0.1 8123
-setsocksfirewallproxy USB LAN proxy.example 1080
-setsocksfirewallproxystate USB LAN off
EOF
}

@test "system disables a previously unset proxy on Ctrl-C" {
  settings No "" 0 >saved
  interrupt=1 run -130 system_proxy
  diff -u - changes <<'EOF'
-setsocksfirewallproxy Wi-Fi 127.0.0.1 9999
-setsocksfirewallproxystate Wi-Fi off
EOF
}

@test "system undoes a partial change when activation fails" {
  partial=1 run -7 system_proxy
  grep -x -- '-setsocksfirewallproxy Wi-Fi proxy.example 1080' changes
}

@test "system can still restore a partial change after termination during activation" {
  partial=signal run -143 system_proxy
  grep -x -- '-setsocksfirewallproxy Wi-Fi proxy.example 1080' changes
}

@test "system reports the original settings when it cannot restore them" {
  local original
  original=$(<saved)
  fail=proxy.example run -6 system_proxy
  [[ $(<messages) == *"cannot restore"* && $(<messages) == *"$original"* ]]
  settings No "" 0 >saved
  original=$(<saved)
  : >changes
  fail=off run -6 system_proxy
  [[ $(<messages) == *"cannot restore"* && $(<messages) == *"$original"* ]]
}

@test "system excludes a second tunnel on the same service until restoration finishes" {
  settings No "" 0 >saved
  hold=1 "$my" proxy bastion --system 2>messages 3>&- &
  local first=$!
  for ((i = 0; i < 200; i++)); do
    if [[ -s messages && $(<messages) == *"Ctrl-C to stop"* ]]; then break; fi
    sleep 0.01
  done
  [[ $(<messages) == *"Ctrl-C to stop"* ]]
  [[ $(<saved) == "$(settings Yes 127.0.0.1 9999)" ]]
  run -1 system_proxy --port 1080
  [[ $(<messages) == *"already"*Wi-Fi* && $(wc -l <changes) -eq 1 ]]
  mkdir other
  (
    cd other || exit 1
    settings Yes other.example 8080 >saved
    service=Ethernet system_proxy --service Ethernet --port 1080
    [[ $(<saved) == "$(settings Yes other.example 8080)" ]]
  )
  touch release
  wait "$first"
  [[ $(<saved) == "$(settings No 127.0.0.1 9999)" ]]
  run -0 system_proxy --port 1080
  [[ $(<saved) == "$(settings No 127.0.0.1 9999)" ]]
}

@test "system keeps newer settings when SSH disconnects" {
  settings Yes manual.example 3128 >manual
  run -0 system_proxy
  cmp manual saved
  [[ $(wc -l <changes) -eq 1 ]]
  grep -q 'changed' messages
}

@test "system leaves authenticated, duplicate or unreadable settings alone" {
  local kept
  for kept in "$(settings No proxy.example 1080 1)" "$(settings Yes localhost 9999)" "$(settings Yes 127.0.0.1 9999)" "Error"; do
    echo "$kept" >saved
    run -1 system_proxy
    [[ ! -e changes ]]
  done
}
