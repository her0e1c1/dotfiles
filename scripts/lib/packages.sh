# shellcheck shell=bash

# Homebrewのインストール
install_homebrew() {
  if command -v brew >/dev/null 2>&1; then
    success "Homebrew already installed."
    return
  fi

  if [[ ! -x /opt/homebrew/bin/brew && ! -x /usr/local/bin/brew ]]; then
    info "Installing Homebrew..."
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)" || error "Failed to install Homebrew"
  fi

  local brew_env
  brew_env=$(/opt/homebrew/bin/brew shellenv bash 2>/dev/null || /usr/local/bin/brew shellenv bash) || error "Failed to get Homebrew environment"
  eval "$brew_env" || error "Failed to setup Homebrew environment"
}

# Upgrades belong to `mise run upgrade`. Without this, brew install upgrades outdated formulae and casks.
export HOMEBREW_NO_INSTALL_UPGRADE=1

install_brew_packages() {
  install_homebrew
  info "Installing brew packages..."
  config_packages brew | xargs brew install || error "Failed to install brew packages"
}

install_brew_casks() {
  info "Installing brew cask packages..."
  config_packages cask | xargs brew install --cask || error "Failed to install brew cask packages"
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
  config_packages apt | xargs sudo apt-get install -y --no-upgrade || error "Failed to install apt packages"

  # ロケールの設定
  info "Configuring locale..."
  if ! locale -a | grep -q "en_US.utf8"; then
    info "Generating en_US.UTF-8 locale..."
    sudo sed -i '/en_US.UTF-8/s/^# //g' /etc/locale.gen
    sudo locale-gen en_US.UTF-8 || error "Failed to generate locale"
  else
    echo "  ✅ en_US.UTF-8 locale already generated."
  fi

  sudo update-locale LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 LANGUAGE=en_US.UTF-8 || error "Failed to update locale"

  success "Apt packages installation completed"
}
