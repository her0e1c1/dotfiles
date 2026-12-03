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
  macos) bash "$SCRIPTS_DIR/macos.sh" ;;
  macos-server-prefs) bash "$SCRIPTS_DIR/macos-server-prefs.sh" ;;
  hostname) configure_hostname ;;
  macos-server) bash "$SCRIPTS_DIR/macos-server.sh" ;;
  *) error "Unknown step: $1" ;;
  esac
}

# メイン処理
main() {
  local target='' step phase phase_steps
  local steps=() phases=()

  # オプション解析
  while [[ $# -gt 0 ]]; do
    case $1 in
    --step)
      [[ $# -ge 2 ]] || error "--step requires a value"
      steps+=("$2")
      shift 2
      ;;
    --phase)
      [[ $# -ge 2 ]] || error "--phase requires a value"
      phases+=("$2")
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
    [[ ${#phases[@]} -gt 0 ]] || phases=(install sync sudo)
    for phase in "${phases[@]}"; do
      phase_steps=$(config_array "$target" "$phase")
      [[ -n "$phase_steps" ]] || error "No $phase steps for $target in scripts/targets.toml"
      while IFS= read -r step; do
        steps+=("$step")
      done <<<"$phase_steps"
    done
  elif [[ ${#phases[@]} -gt 0 ]]; then
    error "Use --step or --phase, not both"
  fi

  echo "=== Dotfiles Installer ==="
  info "Detected OS: $OS"
  info "Target: $target"

  [[ -e "$ENV_FILE" ]] || printf 'TARGET=%s\n' "$target" >"$ENV_FILE"

  for step in "${steps[@]}"; do
    run_step "$step"
  done

  echo

  echo "🎉 Install completed!"
}

# スクリプト実行
main "$@"
