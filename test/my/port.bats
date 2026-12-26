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
    my "$@"' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "list defaults to all TCP listeners and accepts one numeric port" {
  export listeners=server
  run -0 invoke_port port
  [[ ${lines[0]} == "lsof -nP -iTCP -sTCP:LISTEN" ]]
  run -0 invoke_port pt list 65535
  [[ ${lines[0]} == "lsof -nP -iTCP:65535 -sTCP:LISTEN" ]]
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
  done
}

@test "find skips a busy loopback port and releases the result" {
  run -0 python3 - "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" <<'PY'
import socket
import subprocess
import sys

with socket.socket() as busy, socket.socket() as check:
    busy.bind(("127.0.0.1", 0))
    busy.listen()
    start = busy.getsockname()[1]
    def find(port):
        return int(subprocess.check_output(["bash", "-c", 'source "$0"; my pt find "$1"', sys.argv[1], str(port)]))
    found = find(start)
    assert found > start
    assert find(found) == found
    check.bind(("127.0.0.1", found))
PY
}

port_action() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    lsof() {
      case "$*" in
      *-Fpcn) printf "%s\n" p123 cnode "n[::1]:3000" "n*:3000" ;;
      *-Fn0) printf "p123\0\nfcwd\0n%s\0\n" "$workdir" ;;
      *-iTCP:3000*) printf "%s\n" "${listeners-123}" ;;
      *) return 1 ;;
      esac
    }
    fzf() {
      if [[ -n $cancel ]]; then
        cat >/dev/null
        return 130
      fi
      cat
    }
    ps() { echo "ps $*"; }
    wslview() { echo "browser $*"; }
    kill() { echo "unexpected signal"; }
    my "$@" && pwd' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "info and pick show the listener command, parent PID and cwd" {
  export workdir="$BATS_TEST_TMPDIR/my project"
  run -0 port_action port info 3000
  [[ ${lines[0]} == "ps -ww -p 123 -o pid,ppid,command" ]]
  [[ ${lines[1]} == "CWD: $workdir" ]]
  local expected=$output
  run -0 port_action pt pick
  [[ $output == "$expected" ]]
}

@test "cd changes the calling shell directory only for an unambiguous listener" {
  export workdir="$BATS_TEST_TMPDIR/my project"
  mkdir "$workdir"
  run -0 port_action port cd 3000
  [[ $output == "$workdir" ]]
  run -0 port_action pt pick cd
  [[ $output == "$workdir" ]]
  listeners=$'123\n456' run -1 port_action pt cd 3000
  [[ $output == *"multiple listeners"* ]]
  workdir='' run -1 port_action pt cd 3000
  [[ $output == *"cannot read working directory"* ]]
}

@test "open uses a localhost URL and cancelling pick opens nothing" {
  run -0 port_action pt open 8080
  [[ ${lines[0]} == "browser http://localhost:8080" ]]
  run -0 port_action pt pick open
  [[ ${lines[0]} == "browser http://localhost:3000" ]]
  cancel=1 run -130 port_action pt pick open
  [[ -z $output ]]
}

@test "pick excludes kill and new actions require one valid port" {
  run -2 port_action pt pick kill
  run -2 port_action pt pick cd 3000
  for action in info cd find open; do
    run -2 port_action pt "$action"
    run -2 port_action pt "$action" 65536
    run -2 port_action pt "$action" 80 81
  done
}
