# shellcheck shell=bash

# Every file under home/ is linked to the same path under $HOME.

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

    mkdir -p "$(dirname "$target_path")"
    if [ -L "$target_path" ] || [ ! -e "$target_path" ]; then
      ln -sfn "$source_path" "$target_path"
      echo "  linked: $relative_path"
    else
      echo "  skipped: $relative_path already exists and is not a symlink"
    fi
  done < <(find "$home_dir" -type f ! -name .DS_Store -print0)

  success "Dotfiles installation completed"
}
