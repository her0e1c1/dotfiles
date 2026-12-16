#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Report how this machine differs from the repository, and fail when it finds a difference. With
# --fix, remove broken links, run each step with a finding, and fail only on what remains. It does
# not check macOS defaults or the settings of the system phase.
#
# Usage: doctor.sh [TARGET] [--fix]

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

problems=0
fix=false
step_checked=true

problem() {
  echo "❌ $1"
  problems=$((problems + 1))
}

# Usage: expect_link LINK SOURCE
expect_link() {
  if [[ "$(readlink "$1")" != "$2" ]]; then
    problem "Not linked: ~/${1#"$HOME"/}"
  fi
}

check_dotfiles() {
  local source_path list
  if list=$(collect_file_list home_files); then
    while IFS= read -r -d '' source_path; do
      expect_link "$HOME/${source_path#"$DOTFILES_DIR"/home/}" "$source_path"
    done < <(read_file_list "$list")
  else
    problem "Could not enumerate files in $DOTFILES_DIR/home"
  fi
  if karabiner_enabled; then
    expect_link "$HOME/$KARABINER_DIR" "$DOTFILES_DIR/home/$KARABINER_DIR"
  fi
  if [[ -L "$HOME/$CLAUDE_SETTINGS" ]] ||
    ! jq -e --argjson merged "$(merged_claude_settings)" '. == $merged' "$HOME/$CLAUDE_SETTINGS" >/dev/null 2>&1; then
    problem "Not merged: config/claude/settings.json into ~/$CLAUDE_SETTINGS"
  fi

  if ! grep -qxF "$BASH_PROFILE_LINE" "$HOME/.bash_profile" 2>/dev/null; then
    problem 'The ~/.bash_profile does not load ~/.bashrc'
  fi
}

# Print each path, relative to home/, that home/ held in a commit, and its parent directories,
# NUL-separated. Sync links only files that ~/dotfiles has, so these paths cover every link it made
# at any depth, without walking the large trees under ~ such as ~/.npm. --all reaches the untracked
# files that mise run clean stashes. A parent can be a link, such as ~/.config/karabiner.
home_history_paths() {
  local path
  git -C "$DOTFILES_DIR" log --all --full-history --format= --name-only --no-renames -z -- home |
    while IFS= read -r -d '' path; do
      path=${path#home/}
      printf '%s\0' "$path"
      while [[ "$path" == */* ]]; do
        path=${path%/*}
        printf '%s\0' "$path"
      done
    done | sort -zu
}

# Links that sync once made and the repository no longer has. With --fix, also remove the
# directories that only held them, such as the folder of a deleted skill.
check_broken_links() {
  local path link dir list
  if ! list=$(collect_file_list home_history_paths); then
    problem "Could not list the files that $DOTFILES_DIR/home held"
    return
  fi
  while IFS= read -r -d '' path; do
    link="$HOME/$path"
    [[ -L "$link" && "$(readlink "$link")" == "$DOTFILES_DIR"/* && ! -e "$link" ]] || continue
    if [[ $fix == true ]]; then
      rm "$link"
      echo "Removed broken link: ~/$path"
      dir=${link%/*}
      while [[ "$dir" != "$HOME" ]] && rmdir "$dir" 2>/dev/null; do
        echo "Removed empty directory: ~/${dir#"$HOME"/}"
        dir=${dir%/*}
      done
    else
      problem "Broken link: ~/$path"
    fi
  done < <(read_file_list "$list")
}

check_vscode() {
  local user_dir file
  user_dir=$(vscode_user_dir)
  vscode_settings_needed || return 0
  for file in "${VSCODE_FILES[@]}"; do
    expect_link "$user_dir/$file" "$DOTFILES_DIR/config/vscode/$file"
  done
}

# Usage: check_packages SECTION INSTALLED_NAMES
check_packages() {
  local section=$1 installed=$2 packages package
  case $section in
  cask) packages=$(cask_packages) ;;
  apt) packages=$(apt_packages) ;;
  *) packages=$(config_packages "$section") ;;
  esac
  while IFS= read -r package; do
    if ! grep -qxF -- "$package" <<<"$installed"; then
      problem "Missing $section package: $package"
    fi
  done <<<"$packages"
}

# Usage: check_brew SECTION BREW_LIST_FLAG
check_brew() {
  local installed
  if ! command -v brew >/dev/null; then
    problem "Homebrew is not on PATH, so $1 packages are unchecked"
    return
  fi
  if ! installed=$(brew list "$2" -1); then
    problem "Could not list installed $1 packages; unchecked"
    step_checked=false
    return
  fi
  check_packages "$1" "$installed"
}

check_apt() {
  local installed
  # dpkg-query also lists removed packages that left their config behind.
  if ! installed=$(dpkg-query -W -f='${db:Status-Status} ${Package}\n' | sed -n 's/^installed //p'); then
    problem "Could not list installed apt packages; unchecked"
    step_checked=false
    return
  fi
  check_packages apt "$installed"
}

check_mise_tools() {
  local missing
  if ! missing=$(mise -C "$HOME" ls --global --missing --no-header); then
    problem "Could not list the mise tools"
  elif [[ -n "$missing" ]]; then
    problem "Missing mise tools:"
    echo "$missing"
  fi
}

check_checkout() {
  local changes
  if ! changes=$(git --no-optional-locks -C "$DOTFILES_DIR" status --short 2>&1); then
    problem "Could not read the git status of ~/dotfiles: $changes"
  elif [[ -n "$changes" ]]; then
    problem "Uncommitted changes in ~/dotfiles, which can stop mise run sync (mise run clean stashes them):"
    echo "$changes"
  fi
}

# Freshness is left to sync.
check_repositories() {
  local repo dir
  for repo in $(repositories); do
    dir=$(repository_dir "$repo")
    is_clone "$repo" "$dir" || problem "Not cloned: $repo into ~/${dir#"$HOME"/}"
  done
}

check_neovim() {
  neovim_image_enabled || return 0
  # Freshness is left to sync, as for the clones.
  docker image inspect nvim:stable >/dev/null 2>&1 || problem "The Neovim image nvim:stable is not built"
}

check_auto_sync() {
  if auto_sync_enabled; then
    auto_sync_installed || problem "The hourly auto-sync agent is missing, stale, or not loaded"
  elif [[ -e "$AUTO_SYNC_PLIST" ]]; then
    problem "The hourly auto-sync agent is installed, but AUTO_SYNC=on is not set in .env"
  fi
}

check_step() {
  case $1 in
  dotfiles) check_dotfiles ;;
  mise-tools) check_mise_tools ;;
  vscode) check_vscode ;;
  brew) check_brew brew --formula ;;
  cask) check_brew cask --cask ;;
  apt) check_apt ;;
  claude-plugins)
    bash "$SCRIPTS_DIR/claude-plugins.sh" check || problem "Claude Code plugin missing or disabled"
    ;;
  gh-extensions)
    bash "$SCRIPTS_DIR/gh-extensions.sh" check || problem "Missing GitHub CLI extension"
    ;;
  repositories) check_repositories ;;
  neovim) check_neovim ;;
  auto-sync) check_auto_sync ;;
  macos) ;;
  *) error "No doctor check for the step in scripts/targets.toml: $1" ;;
  esac
}

# Check a step. With --fix, also run a step that has a finding and check it again, so that only
# what remains counts as a problem.
# Usage: doctor_step TARGET PHASE STEP
doctor_step() {
  local before=$problems
  step_checked=true
  check_step "$3"
  if [[ $fix == false || $step_checked == false ]] || ((problems == before)); then
    return
  fi
  info "Fixing $3..."
  # A failed fix must not stop the other steps. The second check reports what it left.
  bash "$SCRIPTS_DIR/$2.sh" "$1" --step "$3" || true
  problems=$before
  check_step "$3"
}

main() {
  local target='' phase phase_steps step
  while [[ $# -gt 0 ]]; do
    case $1 in
    --fix) fix=true ;;
    -*) error "Unknown option: $1" ;;
    *) target=$1 ;;
    esac
    shift
  done
  target=$(resolve_target "$target")
  [[ -d "$DOTFILES_DIR/home" ]] || error "$DOTFILES_DIR/home is missing. Run scripts/bootstrap.sh first."

  info "Checking $target on $OS"
  check_checkout
  check_broken_links
  for phase in install sync; do
    phase_steps=$(config_array "$target" "$phase")
    # Read the steps from fd 3 so that a fix can prompt on stdin.
    while IFS= read -r step <&3; do
      doctor_step "$target" "$phase" "$step"
    done 3<<<"$phase_steps"
  done

  if ((problems == 0)); then
    success "No problems found"
  elif [[ $fix == true ]]; then
    error "Problems left: $problems"
  else
    error "Problems found: $problems. mise run doctor-fix repairs links, packages, plugins, and clones."
  fi
}

main "$@"
