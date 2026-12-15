# shellcheck shell=bash

# Every file under home/ is linked to the same path under $HOME.
# This is a sync, so the repository wins: replacing a destination file without a backup is intended.

BASH_PROFILE_LINE='source ~/.bashrc'

# Karabiner-Elements does not notice changes to a linked karabiner.json, so its manual says to link
# the whole directory instead. home_files leaves this directory out, and KARABINER=on in $ENV_FILE
# turns the link on.
KARABINER_DIR=.config/karabiner

karabiner_enabled() {
  [[ -f "$ENV_FILE" && "$(sed -n 's/^KARABINER=//p' "$ENV_FILE")" == on ]]
}

# Print the files to link, NUL-separated.
home_files() {
  find "$DOTFILES_DIR/home" -path "$DOTFILES_DIR/home/$KARABINER_DIR" -prune -o \
    \( -type f -o -type l \) ! -name .DS_Store -print0
}

link_karabiner_dir() {
  local target_path="$HOME/$KARABINER_DIR"
  karabiner_enabled || return 0
  # A real directory is kept, because it may hold files that Karabiner-Elements wrote.
  if [[ -d "$target_path" && ! -L "$target_path" ]]; then
    echo "  warning: ~/$KARABINER_DIR is a directory, so it was not linked. Move it away and sync again."
    return
  fi
  mkdir -p "$(dirname "$target_path")"
  ln -sfn "$DOTFILES_DIR/home/$KARABINER_DIR" "$target_path"
  echo "  linked: $KARABINER_DIR"
}

# Print the skill directory that holds PATH when $HOME already has a skill of that name that is not
# the repository's copy. The sync keeps that skill and links none of its files.
# Usage: personal_skill PATH, relative to home/
personal_skill() {
  local pattern='^\.(agents|claude)/skills/[^/]+' skill
  [[ "$1" =~ $pattern ]] || return 1
  skill=${BASH_REMATCH[0]}
  [[ -e "$HOME/$skill/SKILL.md" || -L "$HOME/$skill/SKILL.md" ]] || return 1
  [[ ! "$HOME/$skill/SKILL.md" -ef "$DOTFILES_DIR/home/$skill/SKILL.md" ]] || return 1
  echo "$skill"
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

install_dotfiles() {
  info "Installing dotfiles..."
  local home_dir="$DOTFILES_DIR/home" source_path relative_path target_path repo_link list skill kept=''
  [[ -d "$home_dir" ]] || error "$home_dir is missing. Run scripts/bootstrap.sh first."

  list=$(collect_file_list home_files) || error "Could not enumerate files in $home_dir"
  while IFS= read -r -d '' source_path; do
    relative_path="${source_path#"$home_dir"/}"
    target_path="$HOME/$relative_path"

    # find lists the files of one skill together, so each kept skill is reported once.
    if skill=$(personal_skill "$relative_path"); then
      [[ "$skill" == "$kept" ]] || echo "  warning: ~/$skill is your own skill, so the dotfiles skill of that name was not linked."
      kept=$skill
      continue
    fi

    # ln would silently create the link inside a real directory.
    [[ -L "$target_path" || ! -d "$target_path" ]] || error "$target_path is a directory. Move or remove it."

    # ln would follow such a parent and replace files in the repository.
    repo_link=$(link_into_repo "$(dirname "$target_path")")
    [[ -z "$repo_link" ]] || error "$repo_link is a link into $DOTFILES_DIR. Remove that link."

    mkdir -p "$(dirname "$target_path")"
    ln -sfn "$source_path" "$target_path"
    echo "  linked: $relative_path"
  done < <(read_file_list "$list")

  link_karabiner_dir
  ensure_bash_profile
  write_git_identity

  success "Dotfiles installation completed"
}
