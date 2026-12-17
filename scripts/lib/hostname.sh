# shellcheck shell=bash

check_local_hostname() {
  local hostname LC_ALL=C
  hostname=$(env_value LOCAL_HOSTNAME)
  [[ -z "$hostname" || "$hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
    error "Invalid LOCAL_HOSTNAME: use a local hostname such as mini.local."
}

configure_hostname() {
  local hostname current
  hostname=$(env_value LOCAL_HOSTNAME)
  [[ -n "$hostname" ]] || return 0
  # scutil fails for a name that was never set, which the comparison treats as different.
  current=$(scutil --get HostName 2>/dev/null) || true
  [[ "$current" == "$hostname" ]] || sudo scutil --set HostName "$hostname"
  # Bonjour appends .local to the LocalHostName.
  current=$(scutil --get LocalHostName 2>/dev/null) || true
  [[ "$current" == "${hostname%.local}" ]] || sudo scutil --set LocalHostName "${hostname%.local}"
}
