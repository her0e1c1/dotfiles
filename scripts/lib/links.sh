# shellcheck shell=bash

# Every file under home/ is linked to the same path under $HOME, except the paths below.
# This is a sync, so the repository wins: replacing a destination file without a backup is intended.

BASH_PROFILE_LINE='source ~/.bashrc'

# Directories linked whole. Karabiner-Elements does not see changes to a linked karabiner.json, so its
# manual says to link ~/.config/karabiner instead. The settings it saves then show in git status.
HOME_DIR_LINKS=(.config/karabiner)

# JSON settings that the app also writes, such as Claude Code's enabled plugins and Copilot's trusted
# folders. A link would put those writes into the repository, so the sync merges the keys from the
# repository into the app's own file instead, and the app keeps every other key.
HOME_JSON_SETTINGS=(.claude/settings.json .copilot/settings.json)

# Print the files to link, NUL-separated.
home_files() {
  local args=() path
  for path in "${HOME_DIR_LINKS[@]}" "${HOME_JSON_SETTINGS[@]}"; do
    args+=(-path "$DOTFILES_DIR/home/$path" -prune -o)
  done
  find "$DOTFILES_DIR/home" "${args[@]}" \( -type f -o -type l \) ! -name .DS_Store -print0
}

# Capture NUL-delimited paths before any consumer acts on them.
collect_file_list() {
  local list
  list=$(mktemp) || return 1
  if ! "$@" >"$list"; then
    rm -f "$list"
    return 1
  fi
  printf '%s\n' "$list"
}

# Print a list that collect_file_list wrote, and delete it. rm runs once the list is open, so a
# consumer that stops early leaves no temporary file.
# shellcheck disable=SC2094
read_file_list() {
  {
    rm "$1"
    cat
  } <"$1"
}

# ~/.bash_profile is a local file, not a link, because Docker Desktop and other tools append
# machine-specific lines to it.
ensure_bash_profile() {
  local profile="$HOME/.bash_profile" line=$BASH_PROFILE_LINE

  # Drop a dangling link. Appending through it would write into its old target.
  [[ ! -L "$profile" || -e "$profile" ]] || rm "$profile"

  ! grep -qxF "$line" "$profile" 2>/dev/null || return 0

  # Keep the new line separate when the file does not end with a newline.
  [[ ! -s "$profile" || -z "$(tail -c1 "$profile")" ]] || echo >>"$profile"
  echo "$line" >>"$profile"
  echo "  added to .bash_profile: $line"
}

# Print the closest directory, from DIR up to $HOME, that is a link into the repository.
# Usage: link_into_repo DIR
link_into_repo() {
  local dir=$1 repo
  repo=$(CDPATH='' cd -P -- "$DOTFILES_DIR" && pwd)
  while [[ "$dir" == "$HOME"/* ]]; do
    if [[ -L "$dir" && "$(CDPATH='' cd -P -- "$dir" 2>/dev/null && pwd)/" == "$repo"/* ]]; then
      echo "$dir"
      return
    fi
    dir=${dir%/*}
  done
}

# Write the Git identity from GIT_USER_NAME and GIT_USER_EMAIL in $ENV_FILE to the file that
# home/.gitconfig includes. Without a name, no file is written and useConfigOnly makes git commit fail.
write_git_identity() {
  local identity="$HOME/.config/git/identity" name email
  name=$(sed -n 's/^GIT_USER_NAME=//p' "$ENV_FILE" 2>/dev/null | tail -n 1) || true
  email=$(sed -n 's/^GIT_USER_EMAIL=//p' "$ENV_FILE" 2>/dev/null | tail -n 1) || true
  if [[ -z "$name" ]]; then
    rm -f "$identity"
    echo "  warning: GIT_USER_NAME is not set in $ENV_FILE, so git commit will fail"
    return
  fi
  mkdir -p "$(dirname "$identity")"
  git config --file "$identity" user.name "$name"
  git config --file "$identity" user.email "${email:-$name@github.com}"
  echo "  wrote: ${identity#"$HOME"/}"
}

# A real directory may hold settings the app saved, so it stays and is reported, as VS Code's do.
link_home_dirs() {
  local path source_path target_path repo_link
  for path in "${HOME_DIR_LINKS[@]}"; do
    source_path="$DOTFILES_DIR/home/$path"
    target_path="$HOME/$path"
    if [[ -e "$target_path" && ! -L "$target_path" ]]; then
      echo "  ⚠️ Kept ~/$path. Move it away and run this again to link the directory."
      continue
    fi
    repo_link=$(link_into_repo "$(dirname "$target_path")")
    [[ -z "$repo_link" ]] || error "$repo_link is a link into $DOTFILES_DIR. Remove that link."
    mkdir -p "$(dirname "$target_path")"
    ln -sfn "$source_path" "$target_path"
    echo "  linked: $path/"
  done
}

# Print the app's file with the repository's keys merged in. Nested objects merge key by key, and the
# repository's value wins.
# Usage: merged_json TARGET SOURCE
merged_json() {
  jq --slurp '.[0] * .[1]' "$1" "$2"
}

merge_json_settings() {
  local path source_path target_path merged
  command -v jq >/dev/null || error "jq is not installed. Run the install phase first."
  for path in "${HOME_JSON_SETTINGS[@]}"; do
    source_path="$DOTFILES_DIR/home/$path"
    target_path="$HOME/$path"
    # A link from an earlier sync points into the repository, which the app must not write to.
    [[ ! -L "$target_path" ]] || rm "$target_path"
    mkdir -p "$(dirname "$target_path")"
    if [[ ! -e "$target_path" ]]; then
      cp "$source_path" "$target_path"
    elif merged=$(merged_json "$target_path" "$source_path"); then
      # Write in place, so the file keeps its permissions.
      printf '%s\n' "$merged" >"$target_path"
    else
      echo "  ⚠️ Kept ~/$path, which is not valid JSON. Fix or remove it and run this again."
      continue
    fi
    echo "  merged: $path"
  done
}

install_dotfiles() {
  info "Installing dotfiles..."
  local home_dir="$DOTFILES_DIR/home" source_path relative_path target_path repo_link list
  [[ -d "$home_dir" ]] || error "$home_dir is missing. Run scripts/bootstrap.sh first."

  list=$(collect_file_list home_files) || error "Could not enumerate files in $home_dir"
  while IFS= read -r -d '' source_path; do
    relative_path="${source_path#"$home_dir"/}"
    target_path="$HOME/$relative_path"

    # ln would silently create the link inside a real directory.
    [[ -L "$target_path" || ! -d "$target_path" ]] || error "$target_path is a directory. Move or remove it."

    # ln would follow such a parent and replace files in the repository.
    repo_link=$(link_into_repo "$(dirname "$target_path")")
    [[ -z "$repo_link" ]] || error "$repo_link is a link into $DOTFILES_DIR. Remove that link."

    mkdir -p "$(dirname "$target_path")"
    ln -sfn "$source_path" "$target_path"
    echo "  linked: $relative_path"
  done < <(read_file_list "$list")

  link_home_dirs
  merge_json_settings
  ensure_bash_profile
  write_git_identity

  success "Dotfiles installation completed"
}
