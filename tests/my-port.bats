#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

invoke_port() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    lsof() {
      echo "lsof $*" >&2
      [[ -n $listeners ]] || return 1
      printf "%s\n" "$listeners"
    }
    kill() { echo "kill $*"; }
    my "$@"' "$BATS_TEST_DIRNAME/../home/.config/shell/profile" "$@"
}

@test "list defaults to all TCP listeners and accepts one numeric port" {
  export listeners=server
  run -0 invoke_port port
  [[ ${lines[0]} == "lsof -nP -iTCP -sTCP:LISTEN" ]]
  run -0 invoke_port pt list 65535
  [[ ${lines[0]} == "lsof -nP -iTCP:65535 -sTCP:LISTEN" ]]
}

@test "a bare port inspects listeners without sending signals" {
  export listeners=server
  for name in port pt; do
    run -0 invoke_port "$name" 3000
    [[ $output == $'lsof -nP -iTCP:3000 -sTCP:LISTEN\nserver' ]]
  done
}

@test "kill targets only listener PIDs returned for the requested port" {
  export listeners=$'123\n456'
  run -0 invoke_port pt kill 1
  [[ $output == $'lsof -nP -t -iTCP:1 -sTCP:LISTEN\nkill -9 123\nkill -9 456' ]]
}

@test "no listener and PID zero never signal a process" {
  listeners='' run -1 invoke_port port kill 8080
  [[ $output == *"no visible listener on TCP port 8080" ]]
  listeners=0 run -1 invoke_port port kill 8080
  [[ $output != *"kill -9"* ]]
}

@test "reject missing, multiple and invalid ports before running lsof" {
  run -2 invoke_port port kill
  run -2 invoke_port port kill 80 81
  run -2 invoke_port pt other
  for port in '' 0 08 -1 65536 80,81 80-90 http; do
    run -2 invoke_port port kill "$port"
    [[ $output == Usage:* && $output != *lsof* ]]
    run -2 invoke_port pt list "$port"
    run -2 invoke_port pt "$port"
    [[ $output == Usage:* && $output != *lsof* ]]
  done
}
