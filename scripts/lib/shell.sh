# shellcheck shell=bash

# シェル設定
configure_shell() {
  info "Configuring shell..."
  local login_shell=/bin/bash
  local login_user="${SUDO_USER:-$(id -un)}"
  local account

  if [[ "$OS" == "macos" ]]; then
    if ! command -v brew >/dev/null 2>&1; then
      install_homebrew
    fi
    # Homebrew upgrades an outdated Bash formula when installing it again.
    brew install bash || error "Failed to install or upgrade Bash"
    local bash_prefix
    bash_prefix=$(brew --prefix bash) || error "Failed to locate Homebrew Bash"
    login_shell="$bash_prefix/bin/bash"
    account=$(id -P "$login_user") || error "Failed to read login shell for $login_user"
  else
    account=$(getent passwd "$login_user") || error "Failed to read login shell for $login_user"
  fi

  [[ -x "$login_shell" ]] || error "Bash is not executable at $login_shell"

  # Same policy as install_dotfiles: never overwrite an existing file.
  if [[ -e ~/.bashrc || -L ~/.bashrc ]]; then
    echo "  skipped: .bashrc already exists"
  else
    echo "source ~/.profile" >~/.bashrc || error "Failed to create ~/.bashrc"
    success "Created ~/.bashrc"
  fi

  if [[ -e ~/.bash_profile || -L ~/.bash_profile ]]; then
    echo "  skipped: .bash_profile already exists"
  else
    {
      if [[ "$OS" == "macos" ]]; then
        # Initialize the Homebrew PATH when the new Bash login starts.
        # shellcheck disable=SC2016
        printf 'eval "$(%q shellenv bash)"\n' "$(command -v brew)"
      fi
      echo "source ~/.bashrc"
    } >~/.bash_profile || error "Failed to create ~/.bash_profile"
    success "Created ~/.bash_profile"
  fi

  # chsh requires an approved shell on macOS.
  if [[ "$OS" == "macos" ]] && ! grep -Fxq "$login_shell" /etc/shells; then
    printf '%s\n' "$login_shell" | sudo tee -a /etc/shells >/dev/null || error "Failed to register $login_shell in /etc/shells"
  fi

  if [[ "${account##*:}" != "$login_shell" ]]; then
    sudo chsh -s "$login_shell" "$login_user" || error "Failed to change login shell for $login_user"
    success "Changed login shell to $login_shell. Log out and back in to use it."
  fi
}
