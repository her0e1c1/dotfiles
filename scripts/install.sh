#!/bin/bash
# shellcheck source-path=SCRIPTDIR

set -euo pipefail

DOTFILES_DIR=~/dotfiles
REPO_URL="https://github.com/her0e1c1/dotfiles.git"

# A piped installer has no checkout, so clone first and run the cloned installer.
if [[ -z "${BASH_SOURCE[0]:-}" ]]; then
  [[ -d "$DOTFILES_DIR" ]] || git clone "$REPO_URL" "$DOTFILES_DIR"
  exec bash "$DOTFILES_DIR/scripts/install.sh" "$@"
fi

SCRIPTS_DIR="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
ENV_FILE="$SCRIPTS_DIR/../.env"

# shellcheck source=lib/common.sh
source "$SCRIPTS_DIR/lib/common.sh"
# shellcheck source=lib/links.sh
source "$SCRIPTS_DIR/lib/links.sh"
# shellcheck source=lib/packages.sh
source "$SCRIPTS_DIR/lib/packages.sh"
# shellcheck source=lib/vscode.sh
source "$SCRIPTS_DIR/lib/vscode.sh"
# shellcheck source=lib/shell.sh
source "$SCRIPTS_DIR/lib/shell.sh"
# shellcheck source=lib/macos.sh
source "$SCRIPTS_DIR/lib/macos.sh"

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
    if [[ -z "$target" ]]; then
      target=$(choose_target)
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
