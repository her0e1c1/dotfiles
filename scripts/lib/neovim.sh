# shellcheck shell=bash

# Runs under macOS /bin/bash 3.2.

sync_neovim() {
  if ! env_set NEOVIM_IMAGE; then
    echo "Skipping the Neovim image: NEOVIM_IMAGE is not set in .env"
    return
  fi
  info "Building the Neovim image..."
  mise -C "$DOTFILES_DIR" run nvim:build
}
