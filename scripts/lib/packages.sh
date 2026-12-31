# shellcheck shell=bash

install_homebrew() {
  local installer brew_env

  if command -v brew >/dev/null 2>&1; then
    success "Homebrew already installed."
    return
  fi

  PATH="$PATH:/opt/homebrew/bin:/usr/local/bin"
  if ! command -v brew >/dev/null; then
    info "Installing Homebrew..."
    installer=$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh) ||
      error "Failed to download the Homebrew installer"
    /bin/bash -c "$installer" || error "The Homebrew installer failed"
    command -v brew >/dev/null || error "The Homebrew installer finished, but brew is in neither /opt/homebrew/bin nor /usr/local/bin"
  fi

  brew_env=$(brew shellenv bash) || error "Failed to read the Homebrew environment from brew shellenv"
  eval "$brew_env" || error "Failed to set up the Homebrew environment"
}

export HOMEBREW_NO_INSTALL_UPGRADE=1

extra_packages() {
  env_value "$1" | tr ', ' '[\n*]' | sed '/^$/d'
}

brew_packages() {
  config_packages brew
  extra_packages BREW_PACKAGES
}

install_brew_packages() {
  install_homebrew
  info "Installing brew packages..."
  brew_packages | xargs brew install --formula || error "Failed to install brew packages"
}

cask_packages() {
  config_packages cask
  extra_packages CASK_PACKAGES
  if env_set KARABINER; then
    echo karabiner-elements
  fi
}

install_brew_casks() {
  info "Installing brew cask packages..."
  cask_packages | xargs brew install --cask --adopt || error "Failed to install brew cask packages"
}

upgrade_brew_packages() {
  command -v brew >/dev/null || error "brew is not installed. Run mise run install first."
  brew update || error "Failed to update Homebrew"
  brew upgrade --yes || error "Failed to upgrade brew packages"
}

install_mise_tools() {
  local repo_link
  command -v mise >/dev/null || error "mise is not installed. Run the install phase first."
  info "Installing mise tools..."
  mise -C "$HOME" install --locked || error "Failed to install mise tools"
  repo_link=$(link_into_repo "$HOME/.claude/skills")
  [[ -z "$repo_link" ]] || error "$repo_link is a link into $DOTFILES_DIR. Remove that link."
  mise -C "$HOME" exec -- gh skill install --from-local --force --agent claude-code --scope user \
    "$(mise -C "$HOME" where npm:chrome-devtools-mcp)/lib/node_modules/chrome-devtools-mcp" chrome-devtools-cli ||
    error "Failed to install the chrome-devtools-cli skill"
}

npm_packages() {
  local package state
  extra_packages NPM_PACKAGES | while IFS= read -r package; do
    if [[ ! "$package" =~ ^(@[a-z0-9_.-]+/)?[a-z0-9][a-z0-9_.-]*$ ]]; then
      error "Expected an npm package name: $package"
    fi
    state=missing
    [[ ! -f "$HOME/.local/lib/node_modules/$package/package.json" ]] || state=installed
    [[ "$state" != "$1" ]] || echo "$package"
  done
}

npm_install() {
  local package
  local -a packages=() scripts=(--ignore-scripts)
  [[ -n "$1" ]] || return 0
  while IFS= read -r package; do
    packages+=("$package")
    if [[ "$package" == @anthropic-ai/claude-code ]]; then
      scripts=(--ignore-scripts=false --strict-allow-scripts --allow-scripts=@anthropic-ai/claude-code)
    fi
  done <<<"$1"
  mkdir -p "$HOME/.local/lib"
  mise -C "$HOME" exec -- npm install -g --prefix "$HOME/.local" --min-release-age=7 \
    "${scripts[@]}" -- "${packages[@]}"
}

install_npm_packages() {
  local missing
  missing=$(npm_packages missing) || error "Could not read NPM_PACKAGES"
  npm_install "$missing" || error "Failed to install npm packages"
}

upgrade_npm_packages() {
  local installed
  installed=$(npm_packages installed) || error "Could not read NPM_PACKAGES"
  npm_install "$installed" || error "Failed to upgrade npm packages"
}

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

install_apt_packages() {
  info "Updating apt package list..."
  sudo apt-get update || error "Failed to update apt package list"

  sudo apt-get install -y --no-upgrade extrepo || error "Failed to install extrepo"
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

upgrade_apt_packages() {
  sudo apt-get update || error "Failed to update apt package list"
  sudo apt-get upgrade -y || error "Failed to upgrade apt packages"
}
