# shellcheck shell=bash

VSCODE_HOME="${VSCODE_HOME:-$HOME/Library/Application Support/Code/User}"

# VSCode設定ファイルのインストール
install_vscode_settings() {
  # Linux用のVSCode設定ディレクトリも考慮
  if [[ "$OS" == "ubuntu" ]] || [[ "$OS" == "debian" ]]; then
    VSCODE_HOME="$HOME/.config/Code/User"
  fi

  if [ -d "$VSCODE_HOME" ]; then
    info "Installing VSCode settings..."
    ln -sf "$DOTFILES_DIR/.vscode/settings.json" "$VSCODE_HOME/settings.json" || error "Failed to link VSCode settings.json"
    ln -sf "$DOTFILES_DIR/.vscode/keybindings.json" "$VSCODE_HOME/keybindings.json" || error "Failed to link VSCode keybindings.json"
    success "VSCode settings installed"
  else
    echo "⚠️ VSCode not found, skipping settings installation"
  fi
}
