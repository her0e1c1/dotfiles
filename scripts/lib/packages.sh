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

# brewパッケージのインストール
install_brew_packages() {
  info "Installing brew packages..."
  local pkg
  # fd 3 keeps brew from consuming the package list on stdin.
  while IFS= read -r pkg <&3; do
    if brew list --formula | grep -q "^${pkg}\$"; then
      echo "  ✅ $pkg already installed."
    else
      echo "  ⬇️ Installing $pkg..."
      brew install "$pkg" || error "Failed to install $pkg"
    fi
  done 3< <(config_array brew packages)
  success "Brew packages installation completed"
}

# brew caskパッケージのインストール
install_brew_casks() {
  info "Installing brew cask packages..."
  local cask
  while IFS= read -r cask <&3; do
    if brew list --cask | grep -q "^${cask}\$"; then
      echo "  ✅ $cask already installed."
    else
      echo "  ⬇️ Installing $cask..."
      brew install --cask "$cask" || error "Failed to install $cask"
    fi
  done 3< <(config_array cask packages)
  success "Brew cask packages installation completed"
}

# aptパッケージのインストール
install_apt_packages() {
  info "Updating apt package list..."
  sudo apt update || error "Failed to update apt package list"

  info "Installing apt packages..."
  local pkg
  while IFS= read -r pkg <&3; do
    if dpkg -l | grep -q "^ii  ${pkg}"; then
      echo "  ✅ $pkg already installed."
    else
      echo "  ⬇️ Installing $pkg..."
      sudo apt install -y "$pkg" || error "Failed to install $pkg"
    fi
  done 3< <(config_array apt packages)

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
