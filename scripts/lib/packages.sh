# shellcheck shell=bash

# Homebrewのインストール
install_homebrew() {
  local installer brew_env

  if command -v brew >/dev/null 2>&1; then
    success "Homebrew already installed."
    return
  fi

  # Homebrew's installer puts brew outside PATH, under the Apple Silicon or Intel prefix.
  PATH="$PATH:/opt/homebrew/bin:/usr/local/bin"
  if ! command -v brew >/dev/null; then
    info "Installing Homebrew..."
    # Download before running. bash -c runs the empty output of a failed curl and succeeds.
    installer=$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh) ||
      error "Failed to download the Homebrew installer"
    /bin/bash -c "$installer" || error "The Homebrew installer failed"
    command -v brew >/dev/null || error "The Homebrew installer finished, but brew is in neither /opt/homebrew/bin nor /usr/local/bin"
  fi

  brew_env=$(brew shellenv bash) || error "Failed to read the Homebrew environment from brew shellenv"
  eval "$brew_env" || error "Failed to set up the Homebrew environment"
}

# Upgrades belong to `mise run upgrade`. Without this, brew install upgrades outdated formulae and casks.
export HOMEBREW_NO_INSTALL_UPGRADE=1

# Print the packages that KEY in $ENV_FILE adds for this machine, one per line.
# Usage: extra_packages KEY
extra_packages() {
  env_value "$1" | tr ', ' '[\n*]' | sed '/^$/d'
}

# The formulae of scripts/targets.toml, plus those in BREW_PACKAGES. Shared by the brew step and doctor.sh.
brew_packages() {
  config_packages brew
  extra_packages BREW_PACKAGES
}

install_brew_packages() {
  install_homebrew
  info "Installing brew packages..."
  # --formula rejects a cask in BREW_PACKAGES, which doctor.sh would report as a missing formula forever.
  brew_packages | xargs brew install --formula || error "Failed to install brew packages"
}

# The casks of scripts/targets.toml, plus those in CASK_PACKAGES, and Karabiner-Elements when
# KARABINER=1 in $ENV_FILE links its configuration. Shared by the cask step and doctor.sh.
cask_packages() {
  config_packages cask
  extra_packages CASK_PACKAGES
  if env_set KARABINER; then
    echo karabiner-elements
  fi
}

install_brew_casks() {
  info "Installing brew cask packages..."
  # --adopt takes over an app that was installed by hand, where Homebrew would fail. It keeps the app.
  cask_packages | xargs brew install --cask --adopt || error "Failed to install brew cask packages"
}

# Upgrade every installed formula and cask, listed in scripts/targets.toml or not.
upgrade_brew_packages() {
  command -v brew >/dev/null || error "brew is not installed. Run mise run install first."
  # Ask for the sudo password before the long upgrade, so cask installers that need sudo reuse the
  # cached credentials. Homebrew asks before upgrading by default, and --yes answers it.
  sudo -v || error "Failed to get sudo credentials"
  brew update || error "Failed to update Homebrew"
  brew upgrade --yes || error "Failed to upgrade brew packages"
}

# Install the tools in home/.config/mise/config.toml at the versions in its mise.lock. This runs after
# the dotfiles step, which links both files.
install_mise_tools() {
  local repo_link
  command -v mise >/dev/null || error "mise is not installed. Run the install phase first."
  info "Installing mise tools..."
  # Run from $HOME so that the tools of a project in the current directory stay out.
  mise -C "$HOME" install --locked || error "Failed to install mise tools"
  # gh would write the skill through such a link into the repository.
  repo_link=$(link_into_repo "$HOME/.claude/skills")
  [[ -z "$repo_link" ]] || error "$repo_link is a link into $DOTFILES_DIR. Remove that link."
  # Teaches Claude Code the chrome-devtools command. The package ships the skill, so both stay at one version.
  mise -C "$HOME" exec -- gh skill install --from-local --force --agent claude-code --scope user \
    "$(mise -C "$HOME" where npm:chrome-devtools-mcp)/lib/node_modules/chrome-devtools-mcp" chrome-devtools-cli ||
    error "Failed to install the chrome-devtools-cli skill"
}

# Keep global CLIs on the shell's PATH across mise Node.js upgrades.
missing_npm_packages() {
  local package
  extra_packages NPM_PACKAGES | while IFS= read -r package; do
    if [[ ! "$package" =~ ^(@[a-z0-9_.-]+/)?[a-z0-9][a-z0-9_.-]*$ ]]; then
      error "Expected an npm package name: $package"
    fi
    if [[ ! -f "$HOME/.local/lib/node_modules/$package/package.json" ]]; then
      echo "$package"
    fi
  done
}

install_npm_packages() {
  local missing package
  local -a packages=() scripts=(--ignore-scripts)
  missing=$(missing_npm_packages) || error "Could not read NPM_PACKAGES"
  [[ -n "$missing" ]] || return 0
  while IFS= read -r package; do
    packages+=("$package")
    # Claude Code's postinstall replaces a placeholder with the platform binary.
    if [[ "$package" == @anthropic-ai/claude-code ]]; then
      scripts=(--ignore-scripts=false --strict-allow-scripts --allow-scripts=@anthropic-ai/claude-code)
    fi
  done <<<"$missing"
  # npm checks the global install tree before creating it with --strict-allow-scripts.
  mkdir -p "$HOME/.local/lib"
  mise -C "$HOME" exec -- npm install -g --prefix "$HOME/.local" --min-release-age=7 \
    "${scripts[@]}" -- "${packages[@]}" || error "Failed to install npm packages"
}

# The apt packages of scripts/targets.toml, plus each optional one that apt can find and those in
# APT_PACKAGES. One name apt cannot find fails the whole apt-get install, and Debian's archive lacks some
# that Ubuntu has.
# Shared by the apt step and doctor.sh.
apt_packages() {
  local package
  config_packages apt
  config_array apt optional | while IFS= read -r package; do
    if apt-cache show "$package" >/dev/null 2>&1; then
      echo "$package"
    else
      info "Skipping $package, which apt cannot find on this distribution" >&2
    fi
  done
  extra_packages APT_PACKAGES
}

# aptパッケージのインストール
install_apt_packages() {
  info "Updating apt package list..."
  sudo apt-get update || error "Failed to update apt package list"

  # Adds the apt repositories that scripts/targets.toml lists under extrepo.
  sudo apt-get install -y --no-upgrade extrepo || error "Failed to install extrepo"
  # The installer CI has hit temporary DNS failures fetching extrepo's signing key.
  local repository attempt
  for repository in $(config_array apt extrepo); do
    for attempt in 1 2 3; do
      if sudo extrepo enable "$repository"; then
        break
      fi
      [[ "$attempt" != 3 ]] || error "Failed to enable the $repository apt repository"
      info "Retrying the $repository apt repository in 5 seconds..."
      sleep 5
    done
  done
  sudo apt-get update || error "Failed to update apt package list"

  info "Installing apt packages..."
  apt_packages | xargs sudo apt-get install -y --no-upgrade || error "Failed to install apt packages"

  success "Apt packages installation completed"
}

# Upgrade every installed apt package, listed in scripts/targets.toml or not.
upgrade_apt_packages() {
  sudo apt-get update || error "Failed to update apt package list"
  sudo apt-get upgrade -y || error "Failed to upgrade apt packages"
}
