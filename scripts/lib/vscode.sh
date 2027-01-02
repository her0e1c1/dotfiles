# shellcheck shell=bash

vscode_user_dir() {
  if [[ "$OS" == macos ]]; then
    echo "$HOME/Library/Application Support/Code/User"
  else
    echo "$(wslpath -u "$(cmd.exe /c 'echo %APPDATA%' 2>/dev/null | tr -d '\r')" 2>/dev/null)/Code/User"
  fi
}

vscode_settings_needed() {
  [[ -d "$(vscode_user_dir)" ]] ||
    [[ "$OS" == macos && (-d "/Applications/Visual Studio Code.app" || -d "$HOME/Applications/Visual Studio Code.app") ]]
}

vscode_settings_unedited() {
  local hash
  hash=$(git hash-object "$1") || return 1
  grep -qxF "$hash" < <(git -C "$DOTFILES_DIR" log --format= --raw --no-abbrev -- config/vscode/settings.json | awk '{print $4}')
}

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
  if [[ "$OS" != macos && -L "$target" ]]; then
    echo "⚠️ Kept symlink $target. Move it away and run this again to install a copy."
    return
  fi
  if [[ -e "$target" && ! -L "$target" ]] && ! cmp -s "$source" "$target" && ! vscode_settings_unedited "$target"; then
    echo "⚠️ Kept $target. Move it away and run this again to replace it."
    return
  fi
  if [[ "$OS" == macos ]]; then
    ln -sfn "$source" "$target" || error "Failed to link VSCode settings.json"
  else
    cp "$source" "$target" || error "Failed to copy VSCode settings.json"
  fi
  success "VSCode settings installed"
}
