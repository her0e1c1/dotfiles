# shellcheck shell=bash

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
  local source="$DOTFILES_DIR/config/vscode/settings.json" user_dir target
  user_dir=$(vscode_user_dir)
  target="$user_dir/settings.json"

  if ! vscode_settings_needed; then
    echo "⚠️ VSCode not found, skipping settings installation"
    return
  fi

  # A missing checkout would leave a dangling link.
  [[ -f "$source" ]] || error "$source is missing. Run scripts/bootstrap.sh first."

  info "Installing VSCode settings..."
  mkdir -p "$user_dir" || error "Failed to create $user_dir"
  if [[ -e "$target" && ! -L "$target" ]]; then
    echo "⚠️ Kept $target. Move it away and run this again to link it."
    return
  fi
  ln -sfn "$source" "$target" || error "Failed to link VSCode settings.json"
  success "VSCode settings installed"
}
