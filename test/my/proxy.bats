#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME="$PWD" PATH="$PWD:${my%/*}:$PATH"
  mkdir .ssh
  cat >ssh <<'SH'
#!/bin/bash
echo $$ >ssh.pid
printf '%s\n' "$@" >ssh.args
while (( $# )); do
  case $1 in
    -D) echo "socks5h://$2" >url ;;
    --) echo "$2" >host ;;
  esac
  shift
done
[[ -z $fail ]] || exit "$fail"
echo ready
case $mode in
  once) exit 0 ;;
  disconnect)
    for ((i=0; i<300; i++)); do
      [[ ! -e running ]] || exit 255
      sleep 0.01
    done
    exit 99
    ;;
  *) exec sleep 5 ;;
esac
SH
  cat >fzf <<'SH'
#!/bin/bash
cat >choices
[[ -z $cancel ]] || exit 130
echo bastion
SH
  chmod +x ssh fzf
}

@test "proxy opens a foreground loopback tunnel and honors --port" {
  export mode=once
  run -0 --separate-stderr "$my" proxy user@bastion
  [[ -z $output && $stderr == *'socks5h://127.0.0.1:9999 via user@bastion'* ]]
  [[ $(<host) == user@bastion ]]
  grep -x -- '-nNT' ssh.args
  grep -x 'ExitOnForwardFailure=yes' ssh.args
  grep -x 'PermitLocalCommand=yes' ssh.args
  grep -x 'LocalCommand=echo ready' ssh.args
  run -0 "$my" proxy bastion --port 1080
  [[ $(<url) == socks5h://127.0.0.1:1080 ]]
}

@test "proxy picks an SSH alias, skipping patterns, and respects cancellation" {
  printf '%s\n' 'Host other bastion' 'Host * !excluded' 'Host bastion' >.ssh/config
  cancel=1 run -130 "$my" proxy
  [[ ! -e ssh.pid ]]
  mode=once run -0 "$my" proxy
  [[ $(<choices) == $'other\nbastion' && $(<host) == bastion ]]
}

@test "proxy scopes both cases of the environment to the child and propagates its exit status" {
  export ALL_PROXY=old http_proxy=old HTTPS_PROXY=old NO_PROXY='*' no_proxy='*'
  run -42 --separate-stderr "$my" proxy bastion -- bash -s -- --port 'two words' <<'SH'
read -r proxy <url
[[ $proxy =~ ^socks5h://127\.0\.0\.1:[1-9][0-9]*$ ]] || exit 2
[[ $ALL_PROXY == "$proxy" && $all_proxy == "$proxy" ]] || exit 3
[[ $HTTP_PROXY == "$proxy" && $http_proxy == "$proxy" ]] || exit 4
[[ $HTTPS_PROXY == "$proxy" && $https_proxy == "$proxy" ]] || exit 5
[[ -z $no_proxy && -z $NO_PROXY ]] || exit 6
kill -0 "$(<ssh.pid)" || exit 7
printf '%s\n' "$@"
echo diagnostic >&2
exit 42
SH
  [[ $output == $'--port\ntwo words' && $stderr == diagnostic ]]
  [[ $ALL_PROXY == old && $NO_PROXY == '*' ]]
  run ! kill -0 "$(<ssh.pid)"
}

@test "proxy passes the selected port to my ip global without polluting stdout" {
  cat >curl <<'SH'
#!/bin/bash
[[ $https_proxy == socks5h://127.0.0.1:4321 ]] || exit 2
echo 203.0.113.7
SH
  chmod +x curl
  run -0 "$my" proxy bastion --port 4321 -- my ip global
  [[ $output == 203.0.113.7 ]]
  run ! kill -0 "$(<ssh.pid)"
}

@test "proxy never runs the child before readiness and closes SSH if the command is missing" {
  fail=255 run -255 "$my" proxy bastion -- touch ran
  fail=0 run -1 "$my" proxy bastion -- touch ran
  [[ ! -e ran ]]
  run -1 "$my" proxy bastion -- ./missing
  run ! kill -0 "$(<ssh.pid)"
}

@test "proxy stops the command if the tunnel disconnects" {
  mode=disconnect run -255 "$my" proxy bastion -- bash -c 'echo $$ >running; exec sleep 5'
  run ! kill -0 "$(<running)"
}

@test "proxy forwards termination to the child and waits for cleanup" {
  run -143 "$my" proxy bastion -- bash -s <<'SH'
trap 'touch stopped; exit 0' TERM
kill -TERM "$PPID"
for ((i=0; i<100; i++)); do sleep 0.01; done
SH
  [[ -e stopped ]]
  run ! kill -0 "$(<ssh.pid)"
}

@test "proxy rejects ambiguous arguments and invalid ports before SSH" {
  run -2 "$my" proxy one two
  run -2 "$my" proxy bastion --
  run -2 "$my" proxy bastion --system -- true
  run -2 "$my" proxy bastion --service Ethernet
  run -2 "$my" proxy bastion --system --service ''
  for port in '' 0 08 -1 65536 remote:42; do
    run -2 "$my" proxy bastion --port "$port"
  done
  [[ ! -e ssh.pid ]]
}
