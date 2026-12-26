# shellcheck shell=bash

_my_port_find() {
  # A bind probe also catches listeners that lsof cannot see.
  python3 - "$1" <<'PY'
import errno
import socket
import sys

for port in range(int(sys.argv[1]), 65536):
    with socket.socket() as sock:
        try:
            sock.bind(("127.0.0.1", port))
        except OSError as error:
            if error.errno in (errno.EADDRINUSE, errno.EACCES):
                continue
            sys.exit(str(error))
        print(port)
        break
else:
    sys.exit("my port: no available TCP port through 65535")
PY
}

_my_port_pick() {
  local selected
  selected=$(lsof -nP -iTCP -sTCP:LISTEN -Fpcn |
    awk -F: '/^p/ { pid = substr($0, 2) }
             /^c/ { cmd = substr($0, 2) }
             /^n.*:[0-9]+$/ { print $NF, cmd, "PID", pid }' |
    sort -u | fzf --prompt 'TCP > ' --exit-0) || return
  [[ -n $selected ]] || return 1
  _my_port "${1-info}" "${selected%% *}"
}

_my_port() {
  local action=${1-list} port=${2-} pids pid field cwd
  if [[ $action == list && $# -le 1 ]]; then
    lsof -nP -iTCP -sTCP:LISTEN
    return
  fi
  if [[ $action == pick && ($# == 1 || ($# == 2 && $port =~ ^(info|cd|open)$)) ]]; then
    _my_port_pick "${@:2}"
    return
  fi
  if [[ $# != 2 || ! $action =~ ^(list|kill|find|open|info|cd)$ || ! $port =~ ^[1-9][0-9]{0,4}$ ]] || ((port > 65535)); then
    echo "Usage: my {port|pt} [list [PORT] | {find|open|info|cd|kill} PORT | pick [info|open|cd]]" >&2
    return 2
  fi
  if [[ $action == list ]]; then
    lsof -nP -iTCP:"$port" -sTCP:LISTEN
    return
  elif [[ $action == find ]]; then
    _my_port_find "$port"
    return
  elif [[ $action == open ]]; then
    local opener=xdg-open
    if command -v wslview >/dev/null; then
      opener=wslview
    elif [[ $OSTYPE == darwin* ]]; then
      opener=open
    fi
    "$opener" "http://localhost:$port"
    return
  fi

  pids=$(lsof -nP -t -iTCP:"$port" -sTCP:LISTEN) || {
    echo "my port: no visible listener on TCP port $port" >&2
    return 1
  }
  if [[ $action == cd && $pids == *$'\n'* ]]; then
    echo "my port: multiple listeners on TCP port $port, inspect with my port info $port" >&2
    return 1
  fi
  while IFS= read -r pid; do
    # PID 0 would signal the entire process group.
    [[ $pid =~ ^[1-9][0-9]*$ ]] || return 1
    if [[ $action == kill ]]; then
      kill -9 "$pid" || return 1
      continue
    fi

    # NUL-delimited fields preserve spaces and newlines in the working directory.
    cwd=
    while IFS= read -r -d '' field; do
      [[ $field == n/* ]] && cwd=${field#n}
    done < <(lsof -a -p "$pid" -d cwd -Fn0)
    if [[ $action == cd ]]; then
      if [[ -z $cwd ]]; then
        echo "my port: cannot read working directory for PID $pid" >&2
        return 1
      fi
      cd -- "$cwd" || return 1
      return
    fi
    ps -ww -p "$pid" -o pid,ppid,command || return 1
    printf 'CWD: %s\n' "${cwd:-unavailable}"
  done <<<"$pids"
}
