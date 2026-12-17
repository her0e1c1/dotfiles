# shellcheck shell=bash

check_local_hostname() {
  local hostname LC_ALL=C
  hostname=$(env_value LOCAL_HOSTNAME)
  [[ -z "$hostname" || "$hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
    error "Invalid LOCAL_HOSTNAME: use a local hostname such as mini.local."
}

# Print each scutil name that differs from LOCAL_HOSTNAME, and the value it should have, one pair
# per line. Reading them needs no sudo.
hostname_differences() {
  local hostname
  hostname=$(env_value LOCAL_HOSTNAME)
  [[ -n "$hostname" ]] || return 0
  [[ $(scutil --get HostName 2>/dev/null) == "$hostname" ]] || echo "HostName $hostname"
  # Bonjour appends .local to the LocalHostName.
  [[ $(scutil --get LocalHostName 2>/dev/null) == "${hostname%.local}" ]] ||
    echo "LocalHostName ${hostname%.local}"
}

configure_hostname() {
  local name value
  while read -r name value; do
    sudo scutil --set "$name" "$value"
  done < <(hostname_differences)
}
