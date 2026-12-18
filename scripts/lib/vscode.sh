# shellcheck shell=bash

# On WSL the editor is VS Code for Windows, which reads %APPDATA%\Code\User. WSL interop runs
# cmd.exe to read %APPDATA%, and wslpath turns it into a /mnt path. cmd.exe ends lines with CRLF.
vscode_user_dir() {
  if [[ "$OS" == macos ]]; then
    echo "$HOME/Library/Application Support/Code/User"
    return
  fi
  local appdata
  appdata=$(cmd.exe /c 'echo %APPDATA%' 2>/dev/null | tr -d '\r') && [[ -n "$appdata" ]] || return 1
  echo "$(wslpath -u "$appdata")/Code/User"
}

# Usage: vscode_settings_needed USER_DIR
# On macOS the app bundle exists before the first launch creates the user directory.
vscode_settings_needed() {
  [[ -d "$1" ]] ||
    [[ "$OS" == macos && (-d "/Applications/Visual Studio Code.app" || -d "$HOME/Applications/Visual Studio Code.app") ]]
}

# A real file holds settings changed in VS Code itself, so it stays and is reported. On macOS a
# link is replaced. Windows apps cannot follow a link that WSL makes, so WSL gets a copy, and a
# copy that differs from the repository is kept like a real file on macOS.
install_vscode_settings() {
  local source="$DOTFILES_DIR/config/vscode/settings.json" user_dir target

  if ! user_dir=$(vscode_user_dir) || ! vscode_settings_needed "$user_dir"; then
    echo "⚠️ VSCode not found, skipping settings installation"
    return
  fi
  target="$user_dir/settings.json"

  [[ -f "$source" ]] || error "$source is missing. Run scripts/bootstrap.sh first."

  info "Installing VSCode settings..."
  mkdir -p "$user_dir" || error "Failed to create $user_dir"
  if [[ "$OS" == macos ]]; then
    if [[ -e "$target" && ! -L "$target" ]]; then
      echo "⚠️ Kept $target. Move it away and run this again to link it."
      return
    fi
    ln -sfn "$source" "$target" || error "Failed to link VSCode settings.json"
  else
    if [[ -e "$target" ]] && ! cmp -s "$source" "$target"; then
      echo "⚠️ Kept $target. It differs from $source. Move it away and run this again to copy it."
      return
    fi
    cp "$source" "$target" || error "Failed to copy VSCode settings.json"
  fi
  success "VSCode settings installed"
}
