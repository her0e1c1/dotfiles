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

Usage: $0 [OPTIONS] [TARGET]

Targets: macos, macos-server, wsl
The steps and packages of each target are defined in scripts/targets.toml.

Options:
  -h, --help           Show this help message
  --step STEP          Run only STEP instead of the target's steps (repeatable)

Steps: dotfiles, brew, cask, apt, vscode, shell, macos, macos-server

Examples:
  $0 macos             Full installation on macOS
  $0                   Full installation using the saved target in .env
  $0 --step vscode     Install only VSCode settings
  $0 --step macos      Configure only macOS settings
EOF
}

run_step() {
  case $1 in
  dotfiles)
    clone_dotfiles
    install_dotfiles
    ;;
  brew) install_brew_packages ;;
  cask) install_brew_casks ;;
  apt) install_apt_packages ;;
  vscode) install_vscode_settings ;;
  shell) configure_shell ;;
  macos) configure_macos ;;
  macos-server) configure_macos_server ;;
  *) error "Unknown step: $1" ;;
  esac
}

# メイン処理
main() {
  local target='' step
  local steps=()

  # オプション解析
  while [[ $# -gt 0 ]]; do
    case $1 in
    -h | --help)
      show_help
      exit 0
      ;;
    --step)
      [[ $# -ge 2 ]] || error "--step requires a value"
      steps+=("$2")
      shift 2
      ;;
    -*)
      error "Unknown option: $1"
      ;;
    *)
      target=$1
      shift
      ;;
    esac
  done

  if [[ -z "$target" && -f "$ENV_FILE" ]]; then
    target=$(sed -n 's/^TARGET=//p' "$ENV_FILE") || error "Could not read $ENV_FILE"
  fi
  if [[ -z "$target" ]]; then
    target=$(choose_target)
  fi
  validate_target "$target"

  if [[ ${#steps[@]} -eq 0 ]]; then
    while IFS= read -r step; do
      steps+=("$step")
    done < <(config_array "$target" steps)
    [[ ${#steps[@]} -gt 0 ]] || error "No steps for $target in scripts/targets.toml"
  fi

  echo "=== Dotfiles Installer ==="
  info "Detected OS: $OS"
  info "Target: $target"

  if [[ ! -e "$ENV_FILE" && ! -L "$ENV_FILE" ]]; then
    if (set -o noclobber; printf 'TARGET=%s\n' "$target" >"$ENV_FILE"); then
      info "Created $ENV_FILE"
    elif [[ ! -f "$ENV_FILE" ]]; then
      error "Could not create $ENV_FILE"
    fi
  fi

  for step in "${steps[@]}"; do
    run_step "$step"
  done

  echo

  echo "🎉 Install completed!"
}

# スクリプト実行
main "$@"
