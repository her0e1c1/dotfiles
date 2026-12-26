# shellcheck shell=bash

BASH_PROFILE_LINE='source ~/.bashrc'

# Karabiner-Elements does not notice changes to a linked karabiner.json, so its manual says to link
# the whole directory instead. home_files leaves this directory out, and KARABINER=1 in $ENV_FILE
# turns the link on.
KARABINER_DIR=.config/karabiner

home_files() {
  find "$DOTFILES_DIR/home" -path "$DOTFILES_DIR/home/$KARABINER_DIR" -prune -o \
    \( -type f -o -type l \) ! -name .DS_Store -print0
}

link_karabiner_dir() {
  local target_path="$HOME/$KARABINER_DIR"
  env_set KARABINER || return 0
  # A real directory is kept, because it may hold files that Karabiner-Elements wrote.
  if [[ -d "$target_path" && ! -L "$target_path" ]]; then
    echo "  warning: ~/$KARABINER_DIR is a directory, so it was not linked. Move it away and sync again."
    return
  fi
  mkdir -p "$(dirname "$target_path")"
  ln -sfn "$DOTFILES_DIR/home/$KARABINER_DIR" "$target_path"
  echo "  linked: $KARABINER_DIR"
}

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
# Print a list that collect_file_list wrote, and delete it. rm runs once the list is open, so a
# consumer that stops early leaves no temporary file.
# shellcheck disable=SC2094
read_file_list() {
  {
    rm "$1"
    cat
  } <"$1"
}

bash_profile_in_repo() {
  local profile="$HOME/.bash_profile"
  [[ -L "$profile" && "$(realpath "$profile" 2>/dev/null)" == "$(realpath "$DOTFILES_DIR")"/* ]]
}

# ~/.bash_profile is a local file, not a link, because Docker Desktop and other tools append
# machine-specific lines to it.
ensure_bash_profile() {
  local profile="$HOME/.bash_profile" line=$BASH_PROFILE_LINE

  # Drop a dangling link and a link into the repository. Appending would write into the target.
  if [[ -L "$profile" && ! -e "$profile" ]] || bash_profile_in_repo; then
    rm "$profile"
    echo "  removed: .bash_profile, a link"
  fi

  ! grep -qxF "$line" "$profile" 2>/dev/null || return 0

  [[ ! -s "$profile" || -z "$(tail -c1 "$profile")" ]] || echo >>"$profile"
  echo "$line" >>"$profile"
  echo "  added to .bash_profile: $line"
}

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

# Claude Code writes the settings you change in it, such as the theme, to ~/.claude/settings.json,
# so that file is a local file, not a link. Sync merges config/claude/settings.json over it, so the
# repository wins for the keys it sets and every other key stays.
CLAUDE_SETTINGS=.claude/settings.json

merged_claude_settings() {
  local current='{}'
  if [[ -s "$HOME/$CLAUDE_SETTINGS" ]]; then
    current=$(<"$HOME/$CLAUDE_SETTINGS")
  fi
  jq -n --argjson current "$current" --slurpfile shared "$DOTFILES_DIR/config/claude/settings.json" \
    '$current * $shared[0]'
}

merge_claude_settings() {
  local target="$HOME/$CLAUDE_SETTINGS" merged tmp
  merged=$(merged_claude_settings) || error "Could not merge config/claude/settings.json into ~/$CLAUDE_SETTINGS"
  mkdir -p "$(dirname "$target")"
  tmp=$(mktemp "$target.XXXXXX")
  printf '%s\n' "$merged" >"$tmp"
  # mv replaces a link instead of writing through it into the repository.
  mv "$tmp" "$target"
  echo "  merged: config/claude/settings.json into $CLAUDE_SETTINGS"
}

write_git_identity() {
  local identity="$HOME/.config/git/identity" name email
  name=$(env_value GIT_USER_NAME)
  email=$(env_value GIT_USER_EMAIL)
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

LINKS_MANIFEST=${XDG_STATE_HOME:-$HOME/.local/state}/dotfiles/links

stale_links() {
  local path source files
  [[ -f "$LINKS_MANIFEST" ]] || return 0
  files=$(home_files | tr '\0' '\n') || return 1
  while IFS= read -r path; do
    source="$DOTFILES_DIR/home/$path"
    if [[ "$(readlink "$HOME/$path")" == "$source" ]] && ! grep -qxF -- "$source" <<<"$files"; then
      echo "$path"
    fi
  done <"$LINKS_MANIFEST"
}

remove_stale_links() {
  local path
  while IFS= read -r path; do
    rm "$HOME/$path"
    echo "  removed: $path"
    while [[ "$path" == */* ]] && path=${path%/*} && rmdir "$HOME/$path" 2>/dev/null; do
      echo "  removed: $path/"
    done
  done < <(stale_links)
}

install_dotfiles() {
  info "Installing dotfiles..."
  local home_dir="$DOTFILES_DIR/home" source_path relative_path target_path repo_link list linked=
  [[ -d "$home_dir" ]] || error "$home_dir is missing. Run scripts/bootstrap.sh first."
  remove_stale_links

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
    linked+=$relative_path$'\n'
  done < <(read_file_list "$list")
  mkdir -p "$(dirname "$LINKS_MANIFEST")"
  printf '%s' "$linked" >"$LINKS_MANIFEST"

  link_karabiner_dir
  merge_claude_settings
  ensure_bash_profile
  write_git_identity

  success "Dotfiles installation completed"
}
