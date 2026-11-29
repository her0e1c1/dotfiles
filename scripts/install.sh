#!/bin/bash

set -euo pipefail

# 環境変数
DOTFILES_DIR=~/dotfiles
REPO_URL="https://github.com/her0e1c1/dotfiles.git"
VSCODE_HOME="${VSCODE_HOME:-$HOME/Library/Application Support/Code/User}"

# A piped installer loads companion scripts from the cloned repository.
SCRIPTS_DIR="$DOTFILES_DIR/scripts"
if [[ -n "${BASH_SOURCE[0]:-}" ]]; then
  SCRIPTS_DIR="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
fi
ENV_FILE="$SCRIPTS_DIR/../.env"

# 明示的にホーム配下へリンクする dotfiles / directories
DOTFILES_TO_LINK=(
  .tmux.conf
  .gitconfig
  .gitignore_global
  .profile
  .vimrc
  .config/direnv
  # Codex, Copilot CLI, and Gemini CLI discover user skills here.
  .agents/skills
  # Claude Code discovers user skills under ~/.claude/skills.
  .claude/skills
)

# OSの判定
detect_os() {
  if [[ "$OSTYPE" == "darwin"* ]]; then
    echo "macos"
  elif [[ -f /etc/os-release ]]; then
    # shellcheck source=/dev/null
    . /etc/os-release
    echo "${ID}"
  else
    echo "unknown"
  fi
}

OS=$(detect_os)

# CLIツール（Homebrew用）
BREW_PACKAGES=(
  git
  gh
  tmux
  fzf
  direnv
  # Required to activate mise-managed project and local tool settings in the shell
  mise
  tig
)

# CLIツール（apt用）
# dockerは個別にインストールすること
# mise: curl https://mise.run | sh
APT_PACKAGES=(
  git
  gh
  tmux
  fzf
  direnv
  tig
  curl
  build-essential
  locales
)

# GUIアプリ（brew install --cask）
BREW_CASK_PACKAGES=(
  # codex
  antigravity
  chatgpt
  # Claude Desktop includes the Code tab for Claude Code.
  claude
  docker-desktop
  github-copilot-app
  google-chrome
  # Installs the standalone macOS VPN client.
  tailscale-app
  visual-studio-code
  # Required for nvim to render Nerd Font glyphs correctly
  # Settings -> Text -> Font -> Change... -> JetBrainsMono Nerd Font
  font-hack-nerd-font
)

# ヘルプメッセージ表示
show_help() {
  cat <<EOF
=== Dotfiles Installer ===

Usage: $0 [OPTIONS]

Options:
  -h, --help           Show this help message
  --install-dotfiles   Install dotfiles
  --install-packages   Install package manager and packages
  --install-vscode     Install VSCode settings
  --install-shell      Configure Bash and make it the login shell
  --configure-macos    Configure macOS system, input, Dock, and Terminal settings
  --configure-macos-server  Apply server settings and open the iCloud profile

Examples:
  TARGET=macos $0      Full installation on macOS
  $0                   Full installation using the saved target in .env
  $0 --install-vscode  Install only VSCode settings
  $0 --configure-macos  Configure only macOS settings
EOF
}

# エラーメッセージ出力
error() {
  echo "❌ Error: $1" >&2
  exit 1
}

# 成功メッセージ出力
success() {
  echo "✅ $1"
}

# 情報メッセージ出力
info() {
  echo "📦 $1"
}

validate_target() {
  case $1 in
  macos | macos-server)
    [[ "$OS" == macos ]] || error "$1 requires macOS"
    ;;
  wsl)
    if [[ "$OS" != ubuntu && "$OS" != debian ]] ||
      ! grep -qi microsoft /proc/sys/kernel/osrelease; then
      error "wsl requires Ubuntu or Debian running on WSL"
    fi
    ;;
  '')
    error "Set TARGET to macos, macos-server, or wsl in .env or with make install TARGET=..."
    ;;
  *)
    error "Invalid target: $1. Expected macos, macos-server, or wsl"
    ;;
  esac
}

# dotfilesリポジトリの取得
clone_dotfiles() {
  if [ ! -d "$DOTFILES_DIR" ]; then
    info "Cloning dotfiles repo..."
    git clone "$REPO_URL" "$DOTFILES_DIR" || error "Failed to clone dotfiles repository"
  else
    success "dotfiles repo already exists."
  fi
}

# dotfilesのリンク作成
install_dotfiles() {
  info "Installing dotfiles..."
  cd "$DOTFILES_DIR" || error "Failed to change directory to $DOTFILES_DIR"

  for file in "${DOTFILES_TO_LINK[@]}"; do
    local source_path="$DOTFILES_DIR/$file"
    local target_path="$HOME/$file"

    if [ -e "$file" ]; then
      mkdir -p "$(dirname "$target_path")"
      if [ -L "$target_path" ] || [ ! -e "$target_path" ]; then
        ln -sfn "$source_path" "$target_path"
        echo "  linked: $file"
      else
        echo "  skipped: $file already exists and is not a symlink"
      fi
    else
      echo "  skipped: $file not found"
    fi
  done

  success "Dotfiles installation completed"
}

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
  for pkg in "${BREW_PACKAGES[@]}"; do
    if brew list --formula | grep -q "^${pkg}\$"; then
      echo "  ✅ $pkg already installed."
    else
      echo "  ⬇️ Installing $pkg..."
      brew install "$pkg" || error "Failed to install $pkg"
    fi
  done

  info "Installing brew cask packages..."
  for cask in "${BREW_CASK_PACKAGES[@]}"; do
    if brew list --cask | grep -q "^${cask}\$"; then
      echo "  ✅ $cask already installed."
    else
      echo "  ⬇️ Installing $cask..."
      brew install --cask "$cask" || error "Failed to install $cask"
    fi
  done
  success "Brew packages installation completed"
}

# aptパッケージのインストール
install_apt_packages() {
  info "Updating apt package list..."
  sudo apt update || error "Failed to update apt package list"

  info "Installing apt packages..."
  for pkg in "${APT_PACKAGES[@]}"; do
    if dpkg -l | grep -q "^ii  ${pkg}"; then
      echo "  ✅ $pkg already installed."
    else
      echo "  ⬇️ Installing $pkg..."
      sudo apt install -y "$pkg" || error "Failed to install $pkg"
    fi
  done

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

# VSCode設定ファイルのインストール
install_vscode_settings() {
  # Linux用のVSCode設定ディレクトリも考慮
  if [[ "$OS" == "ubuntu" ]] || [[ "$OS" == "debian" ]]; then
    VSCODE_HOME="$HOME/.config/Code/User"
  fi

  if [ -d "$VSCODE_HOME" ]; then
    info "Installing VSCode settings..."
    ln -sf "$DOTFILES_DIR/.vscode/settings.json" "$VSCODE_HOME/settings.json" || error "Failed to link VSCode settings.json"
    ln -sf "$DOTFILES_DIR/.vscode/keybindings.json" "$VSCODE_HOME/keybindings.json" || error "Failed to link VSCode keybindings.json"
    success "VSCode settings installed"
  else
    echo "⚠️ VSCode not found, skipping settings installation"
  fi
}

# シェル設定
configure_shell() {
  info "Configuring shell..."
  local login_shell=/bin/bash
  local login_user="${SUDO_USER:-$(id -un)}"
  local account

  if [[ "$OS" == "macos" ]]; then
    if ! command -v brew >/dev/null 2>&1; then
      install_homebrew
    fi
    # Homebrew upgrades an outdated Bash formula when installing it again.
    brew install bash || error "Failed to install or upgrade Bash"
    local bash_prefix
    bash_prefix=$(brew --prefix bash) || error "Failed to locate Homebrew Bash"
    login_shell="$bash_prefix/bin/bash"
    account=$(id -P "$login_user") || error "Failed to read login shell for $login_user"
  else
    account=$(getent passwd "$login_user") || error "Failed to read login shell for $login_user"
  fi

  [[ -x "$login_shell" ]] || error "Bash is not executable at $login_shell"

  echo "source ~/.profile" >~/.bashrc || error "Failed to create ~/.bashrc"
  success "Created/overwritten ~/.bashrc with 'source ~/.profile'"

  {
    if [[ "$OS" == "macos" ]]; then
      # Initialize the Homebrew PATH when the new Bash login starts.
      # shellcheck disable=SC2016
      printf 'eval "$(%q shellenv bash)"\n' "$(command -v brew)"
    fi
    echo "source ~/.bashrc"
  } >~/.bash_profile || error "Failed to create ~/.bash_profile"
  success "Created/overwritten ~/.bash_profile"

  # chsh requires an approved shell on macOS.
  if [[ "$OS" == "macos" ]] && ! grep -Fxq "$login_shell" /etc/shells; then
    printf '%s\n' "$login_shell" | sudo tee -a /etc/shells >/dev/null || error "Failed to register $login_shell in /etc/shells"
  fi

  if [[ "${account##*:}" != "$login_shell" ]]; then
    sudo chsh -s "$login_shell" "$login_user" || error "Failed to change login shell for $login_user"
    success "Changed login shell to $login_shell. Log out and back in to use it."
  fi
}

configure_macos_hostname() {
  local saved_hostname='' macos_hostname default_hostname LC_ALL=C

  if [[ -e "$ENV_FILE" || -L "$ENV_FILE" ]]; then
    saved_hostname="$(sed -n 's/^MACOS_HOSTNAME=\(..*\)$/\1/p' "$ENV_FILE")"
  fi

  macos_hostname="$saved_hostname"
  if [[ -z "$macos_hostname" ]]; then
    default_hostname="$(id -un).local"
    IFS= read -r -p "macOS hostname [$default_hostname]: " macos_hostname </dev/tty ||
      error "Run setup from a terminal or set MACOS_HOSTNAME=mini.local in $ENV_FILE."
    macos_hostname="${macos_hostname:-$default_hostname}"
  fi

  [[ "$macos_hostname" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]] ||
    error "Set MACOS_HOSTNAME to a name such as mini.local in $ENV_FILE."

  if [[ -z "$saved_hostname" ]]; then
    printf '\nMACOS_HOSTNAME=%s\n' "$macos_hostname" >>"$ENV_FILE"
  fi

  sudo scutil --set HostName "$macos_hostname"
  # Bonjour appends .local to the LocalHostName.
  sudo scutil --set LocalHostName "${macos_hostname%.local}"
}

configure_macos() {
  if [[ "$OS" != "macos" ]]; then
    info "Skipping macOS settings on $OS"
    return
  fi

  bash "$SCRIPTS_DIR/macos.sh"
}

configure_macos_server() {
  validate_target macos-server
  bash "$SCRIPTS_DIR/macos-server.sh"
}

# メイン処理
main() {
  local target=''
  local should_install_dotfiles=false
  local should_install_packages=false
  local should_install_vscode=false
  local should_install_shell=false
  local should_configure_macos=false
  local should_configure_macos_server=false
  local has_install_flag=false

  # オプション解析
  while [[ $# -gt 0 ]]; do
    case $1 in
    -h | --help)
      show_help
      exit 0
      ;;
    --install-dotfiles)
      should_install_dotfiles=true
      has_install_flag=true
      shift
      ;;
    --install-packages)
      should_install_packages=true
      has_install_flag=true
      shift
      ;;
    --install-vscode)
      should_install_vscode=true
      has_install_flag=true
      shift
      ;;
    --install-shell)
      should_install_shell=true
      has_install_flag=true
      shift
      ;;
    --configure-macos)
      should_configure_macos=true
      has_install_flag=true
      shift
      ;;
    --configure-macos-server)
      should_configure_macos_server=true
      has_install_flag=true
      shift
      ;;
    *)
      error "Unknown option: $1"
      ;;
    esac
  done

  # フラグ未指定時は全項目をインストールする
  if [ "$has_install_flag" = false ]; then
    target="${TARGET:-}"
    if [[ -z "$target" && -f "$ENV_FILE" ]]; then
      target=$(sed -n 's/^TARGET=//p' "$ENV_FILE") || error "Could not read $ENV_FILE"
    fi
    validate_target "$target"
    should_install_dotfiles=true
    should_install_packages=true
    should_install_vscode=true
    should_install_shell=true
    if [[ "$target" == macos || "$target" == macos-server ]]; then
      should_configure_macos=true
    fi
    if [[ "$target" == macos-server ]]; then
      should_configure_macos_server=true
    fi
  fi

  echo "=== Dotfiles Installer ==="
  info "Detected OS: $OS"

  if [[ "$should_install_dotfiles" == true ]]; then
    clone_dotfiles
    if [[ -n "$target" && ! -e "$ENV_FILE" && ! -L "$ENV_FILE" ]]; then
      if (set -o noclobber; printf 'TARGET=%s\n' "$target" >"$ENV_FILE"); then
        info "Created $ENV_FILE"
      elif [[ ! -f "$ENV_FILE" ]]; then
        error "Could not create $ENV_FILE"
      fi
    fi
  fi

  if [[ "$should_configure_macos" == true && "$OS" == macos ]]; then
    [[ -d "$SCRIPTS_DIR" ]] || clone_dotfiles
    configure_macos_hostname
  fi

  if [ "$should_install_dotfiles" = true ]; then
    install_dotfiles
  fi

  # パッケージマネージャーとパッケージのインストール
  if [ "$should_install_packages" = true ]; then
    if [[ "$OS" == "macos" ]]; then
      # macOS: Homebrewを使用
      install_homebrew
      install_brew_packages
    elif [[ "$OS" == "ubuntu" ]] || [[ "$OS" == "debian" ]]; then
      # Ubuntu/Debian: aptを使用
      install_apt_packages
    else
      echo "⚠️ Unsupported OS: $OS. Skipping package installation."
    fi
  fi

  # VSCode設定
  if [ "$should_install_vscode" = true ]; then
    install_vscode_settings
  fi

  # シェル設定
  if [ "$should_install_shell" = true ]; then
    configure_shell
  fi

  if [ "$should_configure_macos" = true ]; then
    configure_macos
  fi

  if [ "$should_configure_macos_server" = true ]; then
    configure_macos_server
  fi

  echo

  echo "🎉 Install completed!"
}

# スクリプト実行
main "$@"
