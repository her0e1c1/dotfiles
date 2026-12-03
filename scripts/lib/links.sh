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

# ~/.bash_profile is a local file, not a link, because Docker Desktop and other tools append
# machine-specific lines to it.
ensure_bash_profile() {
  local profile="$HOME/.bash_profile" line='source ~/.bashrc'

  # Drop a dangling link. Appending through it would write into its old target.
  [[ ! -L "$profile" || -e "$profile" ]] || rm "$profile"

  ! grep -qxF "$line" "$profile" 2>/dev/null || return 0

  # Keep the new line separate when the file does not end with a newline.
  [[ ! -s "$profile" || -z "$(tail -c1 "$profile")" ]] || echo >>"$profile"
  echo "$line" >>"$profile"
  echo "  added to .bash_profile: $line"
}

install_dotfiles() {
  info "Installing dotfiles..."
  local home_dir="$DOTFILES_DIR/home" source_path relative_path target_path

  while IFS= read -r -d '' source_path; do
    relative_path="${source_path#"$home_dir"/}"
    target_path="$HOME/$relative_path"

    # ln would silently create the link inside a real directory.
    [[ -L "$target_path" || ! -d "$target_path" ]] || error "$target_path is a directory. Move or remove it."

    mkdir -p "$(dirname "$target_path")"
    ln -sfn "$source_path" "$target_path"
    echo "  linked: $relative_path"
  done < <(find "$home_dir" \( -type f -o -type l \) ! -name .DS_Store -print0)

  ensure_bash_profile

  success "Dotfiles installation completed"
}
