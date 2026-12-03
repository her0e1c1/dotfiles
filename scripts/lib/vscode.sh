# shellcheck shell=bash

VSCODE_FILES=(settings.json keybindings.json)

vscode_user_dir() {
  if [[ "$OS" == macos ]]; then
    echo "$HOME/Library/Application Support/Code/User"
  else
    echo "$HOME/.config/Code/User"
  fi
}

install_vscode_settings() {
  local vscode_home file
  vscode_home=$(vscode_user_dir)

  if [[ ! -d "$vscode_home" ]]; then
    echo "⚠️ VSCode not found, skipping settings installation"
    return
  fi

  info "Installing VSCode settings..."
  for file in "${VSCODE_FILES[@]}"; do
    ln -sf "$DOTFILES_DIR/config/vscode/$file" "$vscode_home/$file" || error "Failed to link VSCode $file"
  done
  success "VSCode settings installed"
}
