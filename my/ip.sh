# shellcheck shell=bash

_my_ip_local() {
  # A UDP connect asks the OS to choose a source address without sending a packet.
  python3 - <<'PY'
import socket
import sys

try:
    with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as sock:
        sock.connect(("192.0.2.1", 80))
        print(sock.getsockname()[0])
except OSError as error:
    sys.exit(f"my ip local: {error}")
PY
}

ip_global() {
  local address
  address=$(curl -fsS --max-time 5 https://api.ipify.org) || return
  python3 - "$address" <<'PY'
import ipaddress
import sys

try:
    print(ipaddress.IPv4Address(sys.argv[1]))
except ValueError:
    sys.exit("my ip global: invalid IPv4 address from ipify")
PY
}

_my_ip() {
  local address failed=0
  if (($# == 0)); then
    address=$(_my_ip_local) || failed=1
    printf 'Local: %s\n' "${address:-unavailable}"
    address=$(ip_global) || failed=1
    printf 'Global: %s\n' "${address:-unavailable}"
    return "$failed"
  elif [[ $# == 1 && $1 == local ]]; then
    _my_ip_local
  elif [[ $# == 1 && $1 == global ]]; then
    ip_global
  else
    echo "Usage: my ip [local|global]" >&2
    return 2
  fi
}
