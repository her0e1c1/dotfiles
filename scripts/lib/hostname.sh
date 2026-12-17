# shellcheck shell=bash

# Print LOCAL_HOSTNAME from .env, or nothing when it is unset or empty. Exit when it is not a local
# hostname.
local_hostname() {
  local hostname LC_ALL=C
  hostname=$(env_value LOCAL_HOSTNAME)
  [[ -z "$hostname" || "$hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
    error "Invalid LOCAL_HOSTNAME: use a local hostname such as mini.local."
  echo "$hostname"
}

configure_hostname() {
  local hostname
  hostname=$(local_hostname)
  [[ -n "$hostname" ]] || return 0
  [[ $(scutil --get HostName 2>/dev/null) == "$hostname" ]] ||
    sudo scutil --set HostName "$hostname"
  # Bonjour appends .local to the LocalHostName.
  [[ $(scutil --get LocalHostName 2>/dev/null) == "${hostname%.local}" ]] ||
    sudo scutil --set LocalHostName "${hostname%.local}"
}
