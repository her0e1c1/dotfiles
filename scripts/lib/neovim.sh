# shellcheck shell=bash

# The Neovim image, which NEOVIM_IMAGE=on in $ENV_FILE turns on. Shared by the neovim sync step and
# doctor.sh. Runs under macOS /bin/bash 3.2.

neovim_image_enabled() {
  [[ -f "$ENV_FILE" && "$(sed -n 's/^NEOVIM_IMAGE=//p' "$ENV_FILE")" == on ]]
}

# The neovim sync step. Build the image through the mise task, so that the build command lives in one
# place. Docker reuses its cache, so a sync that changes nothing is quick.
sync_neovim() {
  if ! neovim_image_enabled; then
    echo "Skipping the Neovim image: NEOVIM_IMAGE=on is not set in .env"
    return
  fi
  info "Building the Neovim image..."
  mise -C "$DOTFILES_DIR" run nvim:build
}
