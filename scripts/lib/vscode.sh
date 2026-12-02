# shellcheck shell=bash

install_vscode_settings() {
  local vscode_home="$HOME/Library/Application Support/Code/User" file
  [[ "$OS" == macos ]] || vscode_home="$HOME/.config/Code/User"

  if [[ ! -d "$vscode_home" ]]; then
    echo "⚠️ VSCode not found, skipping settings installation"
    return
  fi

  info "Installing VSCode settings..."
  for file in settings.json keybindings.json; do
    ln -sf "$DOTFILES_DIR/config/vscode/$file" "$vscode_home/$file" || error "Failed to link VSCode $file"
  done
  success "VSCode settings installed"
}
