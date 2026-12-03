# shellcheck shell=bash

# Every file under home/ is linked to the same path under $HOME.
# This is a sync, so the repository wins: replacing a destination file without a backup is intended.

clone_dotfiles() {
  if [ ! -d "$DOTFILES_DIR" ]; then
    info "Cloning dotfiles repo..."
    git clone "$REPO_URL" "$DOTFILES_DIR" || error "Failed to clone dotfiles repository"
  else
    success "dotfiles repo already exists."
  fi
}

install_dotfiles() {
  info "Installing dotfiles..."
  local home_dir="$DOTFILES_DIR/home" source_path relative_path target_path

  while IFS= read -r -d '' source_path; do
    relative_path="${source_path#"$home_dir"/}"
    target_path="$HOME/$relative_path"

    # ln would create the link inside a real directory and still succeed. Stop instead of deleting its contents.
    [[ ! -d "$target_path" || -L "$target_path" ]] ||
      error "$target_path is a directory. Move or remove it, then run the installer again."

    mkdir -p "$(dirname "$target_path")"
    ln -sfn "$source_path" "$target_path"
    echo "  linked: $relative_path"
  done < <(find "$home_dir" \( -type f -o -type l \) ! -name .DS_Store -print0)

  success "Dotfiles installation completed"
}
