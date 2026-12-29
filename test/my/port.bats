#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$BATS_TEST_TMPDIR/bin"
  cat >"$BATS_TEST_TMPDIR/bin/lsof" <<'SH'
#!/bin/bash
case "$*" in
*-Fpcn) printf '%s\n' p123 cnode "n[::1]:3000" "n*:3000" "n*:http" ;;
*"-p 456 -d cwd -Fn0") printf 'p456\0\nfcwd\0n%s\0\n' "$other_workdir" ;;
*-Fn0) printf 'p123\0\nfcwd\0n%s\0\n' "$workdir" ;;
*-iTCP:3000*) printf '%s\n' "${listeners-123}" ;;
*)
  echo "lsof $*" >&2
  [[ -n $listeners ]] || exit 1
  printf '%s\n' "$listeners"
  ;;
esac
SH
  cat >"$BATS_TEST_TMPDIR/bin/fzf" <<'SH'
#!/bin/bash
if [[ -n $action ]]; then
  printf '%s\n' "$@" >"$BATS_TEST_TMPDIR/menu.args"
  /bin/cat >"$BATS_TEST_TMPDIR/menu.rows"
  /usr/bin/grep "^$action " "$BATS_TEST_TMPDIR/menu.rows" || exit 99
  exit
fi
if [[ -n $cancel || -n $selection ]]; then
  /bin/cat >/dev/null
  [[ -z $selection ]] || echo "$selection"
  exit "${cancel:-0}"
fi
/bin/cat
SH
  for cmd in kill ps wslview; do
    cat >"$BATS_TEST_TMPDIR/bin/$cmd" <<'SH'
#!/bin/bash
echo "${0##*/} $*"
SH
  done
  cat >"$BATS_TEST_TMPDIR/bin/pbcopy" <<'SH'
#!/bin/bash
/bin/cat >"$BATS_TEST_TMPDIR/clipboard"
SH
  chmod +x "$BATS_TEST_TMPDIR/bin/"*
}

invoke_port() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    PATH="$BATS_TEST_TMPDIR/bin"
    start=$PWD
    my "$@" || exit
    if [[ $PWD != "$start" ]]; then pwd; fi' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "list defaults to all TCP listeners and accepts one numeric port" {
  export listeners=server
  run -0 invoke_port port list
  [[ ${lines[0]} == "lsof -nP -iTCP -sTCP:LISTEN" ]]
  run -0 invoke_port pt list 65535
  [[ ${lines[0]} == "lsof -nP -iTCP:65535 -sTCP:LISTEN" ]]
}

@test "kill defaults to TERM for every listener on the requested port" {
  export listeners=$'123\n456'
  run -0 invoke_port pt kill 1
  [[ $output == $'lsof -nP -t -iTCP:1 -sTCP:LISTEN\nkill -TERM 123\nkill -TERM 456' ]]
}

@test "only kill accepts --force and sends KILL" {
  run -0 invoke_port port kill 3000 --force
  [[ $output == "kill -KILL 123" ]]
  run -2 invoke_port port info 3000 --force
}

@test "no listener or an invalid PID prevents all signals" {
  listeners='' run -1 invoke_port port kill 8080
  [[ $output == *"no visible listener on TCP port 8080" ]]
  for pid in 0 -1 042 2147483648 bad; do
    listeners=$'123\n'"$pid" run -1 invoke_port port kill 8080
    [[ $output != *"kill -"* ]]
  done
}

@test "reject missing, multiple and invalid ports before running lsof" {
  run -2 invoke_port pt 80 81
  run -2 invoke_port port kill
  run -2 invoke_port port kill 80 81
  run -2 invoke_port pt other
  for port in '' 0 08 +1 -1 65536 80,81 80-90 http; do
    run -2 invoke_port port kill "$port"
    [[ $output == Error:* && $output != *lsof* ]]
    run -2 invoke_port pt list "$port"
    run -2 invoke_port pt "$port"
  done
}

@test "port, pt and p show the listener menu and open, enter or copy the selected target" {
  export workdir="$BATS_TEST_TMPDIR/Lee's project"
  mkdir "$workdir"
  action=open run -0 invoke_port pt 3000
  [[ $output == "wslview http://localhost:3000" ]]
  grep -F "PID 123" "$BATS_TEST_TMPDIR/menu.rows"
  grep -F "$workdir" "$BATS_TEST_TMPDIR/menu.rows"
  [[ $(awk '{print $1}' "$BATS_TEST_TMPDIR/menu.rows" | sort | xargs) == 'cd copy open' ]]
  action="cd" run -0 invoke_port port 3000
  [[ $output == "$workdir" ]]
  action=copy run -0 invoke_port p 3000
  cmp <(printf 'http://localhost:3000') "$BATS_TEST_TMPDIR/clipboard"
}

@test "cancelling port selection stops before the menu or requested action" {
  export cancel=130
  for name in port pt p; do
    run -130 invoke_port "$name"
    [[ -z $output && ! -e $BATS_TEST_TMPDIR/clipboard ]]
  done
  for subcommand in open info cd; do
    run -130 invoke_port pt "$subcommand"
    [[ -z $output ]]
  done
}

@test "port, pt and p without a port show the menu of the picked port, and cancelling the menu does nothing" {
  export workdir="$BATS_TEST_TMPDIR/my project"
  mkdir "$workdir"
  cat >"$BATS_TEST_TMPDIR/bin/fzf" <<'SH'
#!/bin/bash
if [[ $* == *"TCP > "* ]]; then
  /usr/bin/head -n 1
else
  [[ $* == *"TCP 3000 > "* ]] || exit 99
  [[ -n $action ]] || exit 130
  /usr/bin/grep "^$action "
fi
SH
  for name in port pt p; do
    action=open run -0 invoke_port "$name"
    [[ $output == "wslview http://localhost:3000" ]]
    action="cd" run -0 invoke_port "$name"
    [[ $output == "$workdir" ]]
    action='' run -0 invoke_port "$name"
    [[ -z $output && ! -e $BATS_TEST_TMPDIR/clipboard ]]
  done
}

@test "my pt lets the selected PID determine the directory when several processes share one port" {
  export workdir="$BATS_TEST_TMPDIR/one" other_workdir="$BATS_TEST_TMPDIR/two"
  mkdir "$workdir" "$other_workdir"
  listeners=$'123\n456' action="cd .*PID 456" run -0 invoke_port pt 3000
  [[ $output == "$other_workdir" ]]
  grep -F "PID 123" "$BATS_TEST_TMPDIR/menu.rows"
}

@test "my pt leaves the whole screen to the choices and previews the directory of the chosen one" {
  export workdir="$BATS_TEST_TMPDIR/one" other_workdir="$BATS_TEST_TMPDIR/two"
  mkdir "$workdir" "$other_workdir"
  listeners=$'123\n456' action=open run -0 invoke_port pt 3000
  run ! grep -x -e --header "$BATS_TEST_TMPDIR/menu.args"
  preview=$(grep -A1 -x -e --preview "$BATS_TEST_TMPDIR/menu.args" | tail -n 1)
  row=$(grep "^cd .*PID 456" "$BATS_TEST_TMPDIR/menu.rows")
  printf -v details %q "${row#*$'\t'}"
  run -0 bash -c "${preview//'{2..}'/$details}"
  [[ $output == *"$other_workdir"* && $output != *"$workdir"* ]]
}

@test "the port menu omits missing directories, rejects forged actions and cancels without side effects" {
  action=open run -0 invoke_port pt 3000
  [[ $(awk '{print $1}' "$BATS_TEST_TMPDIR/menu.rows" | sort | xargs) == 'copy open' ]]
  selection="kill 123" run -1 invoke_port pt 3000
  [[ $output == *"Unexpected selection"* ]]
  cancel=130 run -0 invoke_port pt 3000
  [[ -z $output && ! -e $BATS_TEST_TMPDIR/clipboard ]]
  listeners='' run -1 invoke_port pt 3000
  [[ $output == *"no visible listener on TCP port 3000"* ]]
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

@test "info shows the listener command, parent PID and cwd" {
  export workdir="$BATS_TEST_TMPDIR/my project"
  run -0 invoke_port port info 3000
  [[ ${lines[0]} == "ps -ww -p 123 -o pid,ppid,command" ]]
  [[ ${lines[1]} == "CWD: $workdir" ]]
  local expected=$output
  run -0 invoke_port pt info
  [[ $output == "$expected" ]]
}

@test "cd changes the calling shell directory only for an unambiguous listener" {
  export workdir="$BATS_TEST_TMPDIR/my project"$'\nline two'
  mkdir "$workdir"
  run -0 invoke_port port cd 3000
  [[ $output == "$workdir" ]]
  run -0 invoke_port pt cd
  [[ $output == "$workdir" ]]
  listeners=$'123\n456' run -1 invoke_port pt cd 3000
  [[ $output == *"multiple listeners"* ]]
  workdir='' run -1 invoke_port pt cd 3000
  [[ $output == *"cannot read working directory"* ]]
}

@test "open uses a localhost URL and rejects empty or unexpected selections" {
  run -0 invoke_port pt open 8080
  [[ ${lines[0]} == "wslview http://localhost:8080" ]]
  run -0 invoke_port pt open
  [[ ${lines[0]} == "wslview http://localhost:3000" ]]
  cancel=0 run -1 invoke_port pt open
  [[ -z $output ]]
  selection="8080 other PID 42" run -1 invoke_port pt open
  [[ -z $output ]]
}

@test "only info, cd and open pick a port, and every action rejects invalid ports" {
  for action in kill find; do
    run -2 invoke_port pt "$action"
    [[ $output != *"kill -"* ]]
  done
  run -2 invoke_port pt pick
  for action in info cd find open; do
    run -2 invoke_port pt "$action" 65536
    run -2 invoke_port pt "$action" 80 81
  done
}
