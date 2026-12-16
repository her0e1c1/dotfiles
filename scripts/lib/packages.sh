# shellcheck shell=bash

# Print the brew that Homebrew's installer puts outside PATH, under the Apple Silicon or Intel prefix.
find_brew() {
  local brew
  for brew in /opt/homebrew/bin/brew /usr/local/bin/brew; do
    if [[ -x $brew ]]; then
      echo "$brew"
      return
    fi
  done
  return 1
}

# Homebrewのインストール
install_homebrew() {
  local brew installer brew_env

  if command -v brew >/dev/null 2>&1; then
    success "Homebrew already installed."
    return
  fi

  if ! brew=$(find_brew); then
    info "Installing Homebrew..."
    # Download before running. bash -c runs the empty output of a failed curl and succeeds.
    installer=$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh) ||
      error "Failed to download the Homebrew installer"
    /bin/bash -c "$installer" || error "The Homebrew installer failed"
    brew=$(find_brew) || error "The Homebrew installer finished, but brew is in neither /opt/homebrew/bin nor /usr/local/bin"
  fi

  brew_env=$("$brew" shellenv bash) || error "Failed to read the Homebrew environment from $brew shellenv"
  eval "$brew_env" || error "Failed to set up the Homebrew environment"
  command -v brew >/dev/null || error "$brew shellenv did not put brew on PATH"
}

# Upgrades belong to `mise run upgrade`. Without this, brew install upgrades outdated formulae and casks.
export HOMEBREW_NO_INSTALL_UPGRADE=1

install_brew_packages() {
  install_homebrew
  info "Installing brew packages..."
  config_packages brew | xargs brew install || error "Failed to install brew packages"
}

# The casks of scripts/targets.toml, plus Karabiner-Elements when KARABINER=on in $ENV_FILE links its
# configuration. Shared by the cask step and doctor.sh.
cask_packages() {
  config_packages cask
  if karabiner_enabled; then
    echo karabiner-elements
  fi
}

install_brew_casks() {
  info "Installing brew cask packages..."
  cask_packages | xargs brew install --cask || error "Failed to install brew cask packages"
}

# Install the tools in home/.config/mise/config.toml at the versions in its mise.lock. This runs after
# the dotfiles step, which links both files.
install_mise_tools() {
  # bootstrap.sh runs each phase in a new process, which lacks Homebrew's PATH on a new Mac.
  PATH="$PATH:/opt/homebrew/bin:/usr/local/bin"
  command -v mise >/dev/null || error "mise is not installed. Run the install phase first."
  info "Installing mise tools..."
  # Run from $HOME so that the tools of a project in the current directory stay out.
  mise -C "$HOME" install --locked || error "Failed to install mise tools"
}

# The apt packages of scripts/targets.toml, plus each optional one that apt can find. One name apt
# cannot find fails the whole apt-get install, and Debian's archive lacks some that Ubuntu has.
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
}

# aptパッケージのインストール
install_apt_packages() {
  info "Updating apt package list..."
  sudo apt-get update || error "Failed to update apt package list"

  # Required because the Ubuntu and Debian archives lack mise. extrepo adds its signed apt repository.
  sudo apt-get install -y --no-upgrade extrepo || error "Failed to install extrepo"
  # The installer CI has hit temporary DNS failures fetching extrepo's signing key.
  local attempt
  for attempt in 1 2 3; do
    if sudo extrepo enable mise; then
      break
    fi
    [[ "$attempt" != 3 ]] || error "Failed to enable the mise apt repository"
    info "Retrying the mise apt repository in 5 seconds..."
    sleep 5
  done
  sudo apt-get update || error "Failed to update apt package list"

  info "Installing apt packages..."
  apt_packages | xargs sudo apt-get install -y --no-upgrade || error "Failed to install apt packages"

  success "Apt packages installation completed"
}
