# shellcheck shell=bash

VSCODE_FILES=(settings.json keybindings.json)

vscode_user_dir() {
  if [[ "$OS" == macos ]]; then
    echo "$HOME/Library/Application Support/Code/User"
  else
    echo "$HOME/.config/Code/User"
  fi
}

# On macOS the app bundle exists before the first launch creates the user directory.
vscode_settings_needed() {
  [[ -d "$(vscode_user_dir)" ]] ||
    [[ "$OS" == macos && (-d "/Applications/Visual Studio Code.app" || -d "$HOME/Applications/Visual Studio Code.app") ]]
}

# A real file holds settings changed in VS Code itself, so it stays and is reported. A link is
# replaced.
install_vscode_settings() {
  local vscode_home file target kept=false
  vscode_home=$(vscode_user_dir)

  if ! vscode_settings_needed; then
    echo "⚠️ VSCode not found, skipping settings installation"
    return
  fi

  # Check every source first, so a missing checkout leaves no dangling link.
  for file in "${VSCODE_FILES[@]}"; do
    [[ -f "$DOTFILES_DIR/config/vscode/$file" ]] ||
      error "$DOTFILES_DIR/config/vscode/$file is missing. Run scripts/bootstrap.sh first."
  done

  info "Installing VSCode settings..."
  mkdir -p "$vscode_home" || error "Failed to create $vscode_home"
  for file in "${VSCODE_FILES[@]}"; do
    target="$vscode_home/$file"
    if [[ -e "$target" && ! -L "$target" ]]; then
      echo "⚠️ Kept $target. Move it away and run this again to link it."
      kept=true
      continue
    fi
    ln -sfn "$DOTFILES_DIR/config/vscode/$file" "$target" || error "Failed to link VSCode $file"
  done
  [[ $kept == true ]] || success "VSCode settings installed"
}
