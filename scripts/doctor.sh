#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Report how this machine differs from the repository, and fail when it finds a difference. With
# --fix, run each step with a finding, and fail only on what remains. It does not check macOS
# defaults or the macos-server settings.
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
  local source_path path list
  if list=$(collect_file_list home_files); then
    while IFS= read -r -d '' source_path; do
      expect_link "$HOME/${source_path#"$DOTFILES_DIR"/home/}" "$source_path"
    done < <(read_file_list "$list")
  else
    problem "Could not enumerate files in $DOTFILES_DIR/home"
  fi
  if env_set KARABINER; then
    expect_link "$HOME/$KARABINER_DIR" "$DOTFILES_DIR/home/$KARABINER_DIR"
  fi
  if [[ -L "$HOME/$CLAUDE_SETTINGS" ]] ||
    ! jq -e --argjson merged "$(merged_claude_settings)" '. == $merged' "$HOME/$CLAUDE_SETTINGS" >/dev/null 2>&1; then
    problem "Not merged: config/claude/settings.json into ~/$CLAUDE_SETTINGS"
  fi

  if ! grep -qxF "$BASH_PROFILE_LINE" "$HOME/.bash_profile" 2>/dev/null; then
    problem 'The ~/.bash_profile does not load ~/.bashrc'
  fi
  while IFS= read -r path; do
    problem "Broken link: ~/$path"
  done < <(stale_links)
}

check_vscode() {
  local source="$DOTFILES_DIR/config/vscode/settings.json" target
  vscode_settings_needed || return 0
  target="$(vscode_user_dir)/settings.json"
  if [[ "$OS" == macos ]]; then
    expect_link "$target" "$source"
  elif ! cmp -s "$source" "$target"; then
    problem "Not copied: $target"
  fi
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
    # brew list prints a tap package such as docker/tap/sbx by its short name.
    if ! grep -qxF -- "${package##*/}" <<<"$installed"; then
      problem "Missing $section package: $package"
    fi
  done <<<"$packages"
}

# Homebrew loads a non-official tap only after `brew trust`, which `brew install` with a full name
# such as docker/tap/sbx also runs. Report each tap and trust entry that no full name in
# scripts/targets.toml accounts for.
check_brew_taps() {
  local listed taps trusted name
  listed=$({
    config_packages brew
    cask_packages
  } | grep /) || true
  if ! taps=$(brew tap-info --installed --json | jq -r '.[] | select(.official | not) | .name') ||
    ! trusted=$(brew trust --json=v1 | jq -r '.[][]'); then
    problem "Could not list the Homebrew taps and trust entries"
    return
  fi
  while IFS= read -r name; do
    [[ -n "$name" ]] || continue
    grep -qx -- "$name/[^/]*" <<<"$listed" ||
      problem "Homebrew tap not in scripts/targets.toml: $name. Run brew untap $name."
  done <<<"$taps"
  while IFS= read -r name; do
    [[ -n "$name" ]] || continue
    grep -qxF -- "$name" <<<"$listed" || grep -qx -- "$name/[^/]*" <<<"$listed" ||
      problem "Homebrew trusts what scripts/targets.toml does not list: $name. Run brew untrust $name."
  done <<<"$trusted"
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

  if ! cmp -s "$DOTFILES_DIR/config/apt/preferences" "$APT_PREFERENCES"; then
    problem "Not copied: config/apt/preferences to $APT_PREFERENCES"
  fi
  local sources source
  if ! sources=$(apt-cache policy); then
    problem "Could not list the apt sources"
    return
  fi
  # config/apt/preferences gives priority -1 to each source that it does not allow.
  while IFS= read -r source; do
    problem "Blocked apt source, which config/apt/preferences does not allow: $source"
  done < <(awk '$1 == -1 { $1 = ""; print substr($0, 2) }' <<<"$sources")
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
  env_set NEOVIM_IMAGE || return 0
  # Freshness is left to sync, as for the clones.
  docker image inspect nvim:stable >/dev/null 2>&1 || problem "The Neovim image nvim:stable is not built"
}

check_auto_sync() {
  if env_set AUTO_SYNC; then
    auto_sync_installed || problem "The hourly auto-sync agent is missing, stale, or not loaded"
  elif [[ -e "$AUTO_SYNC_PLIST" ]]; then
    problem "The hourly auto-sync agent is installed, but AUTO_SYNC is not set in .env"
  fi
}

check_shell() {
  local target current
  if ! target=$(target_login_shell) || ! current=$(current_login_shell); then
    problem "Could not read the login shell"
  elif [[ "$current" != "$target" ]]; then
    problem "The login shell is $current, not $target. Run mise run system."
  fi
}

check_hostname() {
  local name value
  while read -r name value; do
    problem "The $name is not $value. Run mise run system."
  done < <(hostname_differences)
}

check_step() {
  case $1 in
  dotfiles) check_dotfiles ;;
  mise-tools) check_mise_tools ;;
  vscode) check_vscode ;;
  brew)
    check_brew brew --formula
    check_brew_taps
    ;;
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
  shell) check_shell ;;
  hostname) check_hostname ;;
  macos | macos-server) ;;
  *) error "No doctor check for the step in scripts/targets.toml: $1" ;;
  esac
}

# Check a step. With --fix, also run a step that has a finding and check it again, so that only
# what remains counts as a problem. --fix skips the system phase, because it needs sudo and
# mise run clean runs unattended.
# Usage: doctor_step TARGET PHASE STEP
doctor_step() {
  local before=$problems
  step_checked=true
  check_step "$3"
  if [[ $fix == false || $step_checked == false || $2 == system ]] || ((problems == before)); then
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
  for phase in install sync system; do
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
