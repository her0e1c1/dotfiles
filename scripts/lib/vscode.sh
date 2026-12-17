# shellcheck shell=bash

# Only the macOS targets run the vscode step. scripts/targets.toml says why wsl does not.

vscode_user_dir() {
  echo "$HOME/Library/Application Support/Code/User"
}

# The app bundle exists before the first launch creates the user directory.
vscode_settings_needed() {
  [[ -d "$(vscode_user_dir)" || -d "/Applications/Visual Studio Code.app" || -d "$HOME/Applications/Visual Studio Code.app" ]]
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
