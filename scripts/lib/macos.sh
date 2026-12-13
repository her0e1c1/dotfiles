# shellcheck shell=bash

configure_hostname() {
  local hostname='' LC_ALL=C
  if [[ -f "$ENV_FILE" ]]; then
    hostname=$(sed -n $'s/\r$//; /^LOCAL_HOSTNAME=./s/^LOCAL_HOSTNAME=//p' "$ENV_FILE")
  fi
  [[ -n "$hostname" ]] || return 0
  [[ "$hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
    error "Invalid LOCAL_HOSTNAME: use a local hostname such as mini.local."
  [[ $(scutil --get HostName 2>/dev/null) == "$hostname" ]] ||
    sudo scutil --set HostName "$hostname"
  # Bonjour appends .local to the LocalHostName.
  [[ $(scutil --get LocalHostName 2>/dev/null) == "${hostname%.local}" ]] ||
    sudo scutil --set LocalHostName "${hostname%.local}"
}
