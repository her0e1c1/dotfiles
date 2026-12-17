# shellcheck shell=bash

# The Neovim image, which NEOVIM_IMAGE=on in $ENV_FILE turns on. Runs under macOS /bin/bash 3.2.

# The neovim sync step. Build the image through the mise task, so that the build command lives in one
# place. Docker reuses its cache, so a sync that changes nothing is quick.
sync_neovim() {
  if ! env_on NEOVIM_IMAGE; then
    echo "Skipping the Neovim image: NEOVIM_IMAGE=on is not set in .env"
    return
  fi
  info "Building the Neovim image..."
  mise -C "$DOTFILES_DIR" run nvim:build
}
