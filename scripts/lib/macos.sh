# shellcheck shell=bash

configure_macos() {
  if [[ "$OS" != "macos" ]]; then
    info "Skipping macOS settings on $OS"
    return
  fi

  local hostname='' LC_ALL=C
  if [[ -f "$ENV_FILE" ]]; then
    hostname=$(sed -n '/^LOCAL_HOSTNAME=./s/^LOCAL_HOSTNAME=//p' "$ENV_FILE")
  fi
  if [[ -n "$hostname" ]]; then
    [[ "$hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
      error "Use a local hostname such as mini.local."
    sudo scutil --set HostName "$hostname"
    # Bonjour appends .local to the LocalHostName.
    sudo scutil --set LocalHostName "${hostname%.local}"
  fi

  bash "$SCRIPTS_DIR/macos.sh"
}

configure_macos_server() {
  validate_target macos-server
  bash "$SCRIPTS_DIR/macos-server.sh"
}
