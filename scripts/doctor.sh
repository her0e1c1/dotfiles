#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Report how this machine differs from the repository. Changes nothing, and fails when it finds a
# difference. It does not check macOS defaults or the settings of the system phase.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

problems=0

problem() {
  echo "❌ $1"
  problems=$((problems + 1))
}

# Usage: expect_link LINK SOURCE
expect_link() {
  if [[ "$(readlink "$1")" != "$2" ]]; then
    problem "Not linked: ~/${1#"$HOME"/} (mise run sync)"
  fi
}

check_dotfiles() {
  local source_path
  while IFS= read -r -d '' source_path; do
    expect_link "$HOME/${source_path#"$DOTFILES_DIR"/home/}" "$source_path"
  done < <(home_files)

  if ! grep -qxF "$BASH_PROFILE_LINE" "$HOME/.bash_profile" 2>/dev/null; then
    problem 'The ~/.bash_profile does not load ~/.bashrc (mise run sync)'
  fi
}

# Links that sync once made and the repository no longer has. Everything under home/ is a dot path.
check_broken_links() {
  local link
  while IFS= read -r -d '' link; do
    if [[ "$(readlink "$link")" == "$DOTFILES_DIR"/* && ! -e "$link" ]]; then
      problem "Broken link: ~/${link#"$HOME"/} (remove it)"
    fi
  done < <(find "$HOME"/.[!.]* -maxdepth 3 -type l -print0 2>/dev/null)
}

check_vscode() {
  local user_dir file
  user_dir=$(vscode_user_dir)
  [[ -d "$user_dir" ]] || return 0
  for file in "${VSCODE_FILES[@]}"; do
    expect_link "$user_dir/$file" "$DOTFILES_DIR/config/vscode/$file"
  done
}

# Usage: check_packages SECTION INSTALLED_NAMES
check_packages() {
  local section=$1 installed=$2 packages package
  packages=$(config_packages "$section")
  while IFS= read -r package; do
    if ! grep -qxF -- "$package" <<<"$installed"; then
      problem "Missing $section package: $package (mise run install)"
    fi
  done <<<"$packages"
}

# Usage: check_brew SECTION BREW_LIST_FLAG
check_brew() {
  local installed
  if ! command -v brew >/dev/null; then
    problem "Homebrew is not on PATH, so $1 packages are unchecked (mise run install)"
    return
  fi
  installed=$(brew list "$2" -1)
  check_packages "$1" "$installed"
}

check_apt() {
  local installed
  # dpkg-query also lists removed packages that left their config behind.
  installed=$(dpkg-query -W -f='${db:Status-Status} ${Package}\n' | sed -n 's/^installed //p')
  check_packages apt "$installed"
}

check_checkout() {
  local changes
  if ! changes=$(git --no-optional-locks -C "$DOTFILES_DIR" status --short 2>&1); then
    problem "Could not read the git status of ~/dotfiles: $changes"
  elif [[ -n "$changes" ]]; then
    problem "Uncommitted changes in ~/dotfiles, which can stop mise run update:"
    echo "$changes"
  fi
}

check_step() {
  case $1 in
  dotfiles) check_dotfiles ;;
  vscode) check_vscode ;;
  brew) check_brew brew --formula ;;
  cask) check_brew cask --cask ;;
  apt) check_apt ;;
  claude-plugins)
    bash "$SCRIPTS_DIR/claude-plugins.sh" check || problem "Missing Claude Code plugin (mise run install)"
    ;;
  macos | macos-server-prefs) ;;
  *) error "No doctor check for the step in scripts/targets.toml: $1" ;;
  esac
}

main() {
  local target phase phase_steps step
  target=$(resolve_target "${1:-}")
  [[ -d "$DOTFILES_DIR/home" ]] || error "$DOTFILES_DIR/home is missing. Run scripts/bootstrap.sh first."

  info "Checking $target on $OS"
  check_checkout
  check_broken_links
  for phase in install sync; do
    phase_steps=$(config_array "$target" "$phase")
    while IFS= read -r step; do
      check_step "$step"
    done <<<"$phase_steps"
  done

  ((problems == 0)) || error "Problems found: $problems"
  success "No problems found"
}

main "$@"
