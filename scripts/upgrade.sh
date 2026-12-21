#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Upgrade the packages of the target's package manager, then Claude Code plugins and GitHub CLI extensions.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

target=$(resolve_target "${1:-}")
info "Running upgrade for $target on $OS"

# Upgrade with the package manager whose install step the target lists. brew upgrade also covers casks.
install_steps=$(config_array "$target" install)
while IFS= read -r step; do
  case $step in
  brew) upgrade_brew_packages ;;
  apt) upgrade_apt_packages ;;
  esac
done <<<"$install_steps"

bash "$SCRIPTS_DIR/claude-plugins.sh" upgrade
bash "$SCRIPTS_DIR/gh-extensions.sh" upgrade

success "upgrade completed"
