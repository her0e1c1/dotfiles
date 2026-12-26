#!/usr/bin/env bats

# Test mac_socks5 with stubs for networksetup, sudo and ssh. The real networksetup would change the
# proxy of the machine that runs the tests.

# For run -<status>.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" STUB="$BATS_TEST_TMPDIR/stub"
  mkdir "$HOME" "$STUB"
}

# Prints SOCKS settings as networksetup does. Usage: settings <Yes|No> <server> <port> [login]
settings() {
  printf 'Enabled: %s\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: %s\n' "$1" "$2" "$3" "${4:-0}"
}

# Runs mac_socks5 on the settings in $STUB/wifi. ssh copies them to $STUB/during, then runs $1. A
# networksetup call that matches the pattern $2 fails. /bin/bash is Bash 3.2 on macOS. Functions win
# over every program on PATH, so the real commands never run.
socks5() {
  # shellcheck disable=SC2016
  SSH_RUNS=$1 FAILING=${2:-none} /bin/bash -c '
    networksetup() {
      # shellcheck disable=SC2254
      case $* in $FAILING) return 6 ;; esac
      case $1 in
        -listnetworkserviceorder) echo "(1) Wi-Fi" ;;
        -getsocksfirewallproxy) cat "$STUB/wifi" ;;
        -setsocksfirewallproxy)
          printf "Enabled: Yes\nServer: %s\nPort: %s\nAuthenticated Proxy Enabled: 0\n" "$3" "$4" >"$STUB/wifi"
          ;;
        -setsocksfirewallproxystate)
          sed "s/^Enabled: .*/Enabled: No/" "$STUB/wifi" >"$STUB/new"
          mv "$STUB/new" "$STUB/wifi"
          ;;
      esac
    }
    sudo() { "$@"; }
    ssh() {
      cp "$STUB/wifi" "$STUB/during"
      /bin/bash -c "$SSH_RUNS"
    }
    . "$0" >/dev/null
    # Give the tunnel its own process group, as an interactive shell does, so a stub can send it
    # the signal of Ctrl-C.
    set -m
    mac_socks5 proxy-host
  ' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" 2>&1
}

@test "mac_socks5 puts back the settings that it found, on or off" {
  local enabled
  for enabled in Yes No; do
    settings "$enabled" proxy.example 1080 >"$STUB/wifi"
    socks5 "exit 0"
    diff -u <(settings Yes localhost 9999) "$STUB/during"
    diff -u <(settings "$enabled" proxy.example 1080) "$STUB/wifi"
  done
}

@test "mac_socks5 turns the proxy off when no proxy was set" {
  settings No "" 0 >"$STUB/wifi"
  socks5 "exit 0"
  grep -x "Enabled: No" "$STUB/wifi"
}

@test "mac_socks5 puts the settings back when ssh fails, and returns its status" {
  settings Yes proxy.example 1080 >"$STUB/wifi"
  run -255 socks5 "exit 255"
  diff -u <(settings Yes proxy.example 1080) "$STUB/wifi"
}

@test "mac_socks5 puts the settings back after Ctrl-C" {
  settings Yes proxy.example 1080 >"$STUB/wifi"
  run -130 socks5 "kill -INT 0; sleep 5"
  diff -u <(settings Yes proxy.example 1080) "$STUB/wifi"
}

@test "mac_socks5 reports the lost settings and fails when it cannot put them back" {
  settings Yes proxy.example 1080 >"$STUB/wifi"
  run -6 socks5 "exit 0" "*proxy.example*"
  grep "cannot restore" <<<"$output"
  grep "Server: proxy.example" <<<"$output"
  run ! grep DONE <<<"$output"

  settings No "" 0 >"$STUB/wifi"
  run -6 socks5 "exit 0" "* off"
  grep "cannot restore" <<<"$output"
}

@test "mac_socks5 changes nothing when it could not put the settings back" {
  local kept
  # A login, whose password networksetup does not print. The proxy that mac_socks5 itself sets, left
  # by a killed shell or in use by another one. Output that it does not know.
  for kept in "$(settings No proxy.example 1080 1)" "$(settings Yes localhost 9999)" "Error"; do
    echo "$kept" >"$STUB/wifi"
    run -1 socks5 "exit 0"
    diff -u <(echo "$kept") "$STUB/wifi"
    run ! ls "$STUB/during"
  done
}
