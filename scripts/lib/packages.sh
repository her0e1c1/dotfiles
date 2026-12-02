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

# brew install skips packages that are already installed.
install_brew_packages() {
  install_homebrew
  info "Installing brew packages..."
  local packages
  packages=$(config_packages brew) || error "Failed to read brew packages"
  printf '%s\n' "$packages" | xargs brew install || error "Failed to install brew packages"
}

install_brew_casks() {
  info "Installing brew cask packages..."
  local packages
  packages=$(config_packages cask) || error "Failed to read brew cask packages"
  printf '%s\n' "$packages" | xargs brew install --cask || error "Failed to install brew cask packages"
}

# aptパッケージのインストール
install_apt_packages() {
  info "Updating apt package list..."
  sudo apt update || error "Failed to update apt package list"

  info "Installing apt packages..."
  local packages
  packages=$(config_packages apt) || error "Failed to read apt packages"
  printf '%s\n' "$packages" | xargs sudo apt install -y || error "Failed to install apt packages"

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
