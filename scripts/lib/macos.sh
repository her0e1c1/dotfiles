# shellcheck shell=bash

configure_hostname() {
  local hostname='' current_hostname current_localhostname LC_ALL=C
  if [[ -f "$ENV_FILE" ]]; then
    hostname=$(sed -n '/^LOCAL_HOSTNAME=./s/^LOCAL_HOSTNAME=//p' "$ENV_FILE")
  fi
  [[ -n "$hostname" ]] || return 0
  [[ "$hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
    error "Use a local hostname such as mini.local."
  if current_hostname=$(scutil --get HostName 2>/dev/null) &&
    current_localhostname=$(scutil --get LocalHostName 2>/dev/null) &&
    [[ "$current_hostname" == "$hostname" && "$current_localhostname" == "${hostname%.local}" ]]; then
    return 0
  fi
  sudo scutil --set HostName "$hostname"
  # Bonjour appends .local to the LocalHostName.
  sudo scutil --set LocalHostName "${hostname%.local}"
}
