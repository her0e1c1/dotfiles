# shellcheck shell=bash

# Print the user whose login shell the shell step sets, also when it runs under sudo.
login_user() {
  echo "${SUDO_USER:-$(id -un)}"
}

# Print the Bash that the shell step makes the login shell.
target_login_shell() {
  if [[ "$OS" == "macos" ]]; then
    local bash_prefix
    bash_prefix=$(brew --prefix bash) || return
    echo "$bash_prefix/bin/bash"
  else
    echo /bin/bash
  fi
}

# Print the login shell of the login user. Reading it needs no sudo.
current_login_shell() {
  local account
  if [[ "$OS" == "macos" ]]; then
    account=$(id -P "$(login_user)") || return
  else
    account=$(getent passwd "$(login_user)") || return
  fi
  echo "${account##*:}"
}

# シェル設定
configure_shell() {
  info "Configuring shell..."
  local login_user login_shell current_shell
  login_user=$(login_user)

  [[ "$OS" != "macos" ]] || install_homebrew
  login_shell=$(target_login_shell) || error "Failed to locate Homebrew Bash"
  current_shell=$(current_login_shell) || error "Failed to read login shell for $login_user"

  [[ -x "$login_shell" ]] || error "Bash is not executable at $login_shell. Run the install phase first."

  # chsh requires an approved shell on macOS.
  if [[ "$OS" == "macos" ]] && ! grep -Fxq "$login_shell" /etc/shells; then
    printf '%s\n' "$login_shell" | sudo tee -a /etc/shells >/dev/null || error "Failed to register $login_shell in /etc/shells"
  fi

  if [[ "$current_shell" != "$login_shell" ]]; then
    sudo chsh -s "$login_shell" "$login_user" || error "Failed to change login shell for $login_user"
    success "Changed login shell to $login_shell. Log out and back in to use it."
  fi
}
