# shellcheck shell=bash
# shellcheck source-path=SCRIPTDIR

# Shared by install.sh, sync.sh, and system.sh, which each run the steps of one phase, and by doctor.sh.

DOTFILES_DIR=~/dotfiles
SCRIPTS_DIR="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
ENV_FILE="$SCRIPTS_DIR/../.env"

# shellcheck source=common.sh
source "$SCRIPTS_DIR/lib/common.sh"
# shellcheck source=links.sh
source "$SCRIPTS_DIR/lib/links.sh"
# shellcheck source=packages.sh
source "$SCRIPTS_DIR/lib/packages.sh"
# shellcheck source=vscode.sh
source "$SCRIPTS_DIR/lib/vscode.sh"
# shellcheck source=shell.sh
source "$SCRIPTS_DIR/lib/shell.sh"
# shellcheck source=macos.sh
source "$SCRIPTS_DIR/lib/macos.sh"
# shellcheck source=repositories.sh
source "$SCRIPTS_DIR/lib/repositories.sh"
# shellcheck source=neovim.sh
source "$SCRIPTS_DIR/lib/neovim.sh"

run_step() {
  case $1 in
  dotfiles) install_dotfiles ;;
  mise-tools) install_mise_tools ;;
  brew) install_brew_packages ;;
  cask) install_brew_casks ;;
  apt) install_apt_packages ;;
  claude-plugins) bash "$SCRIPTS_DIR/claude-plugins.sh" install ;;
  vscode) install_vscode_settings ;;
  shell) configure_shell ;;
  macos) bash "$SCRIPTS_DIR/macos.sh" ;;
  macos-server-prefs) bash "$SCRIPTS_DIR/macos-server-prefs.sh" ;;
  hostname) configure_hostname ;;
  macos-server) bash "$SCRIPTS_DIR/macos-server.sh" ;;
  repositories) sync_repositories ;;
  neovim) sync_neovim ;;
  *) error "Unknown step in scripts/targets.toml: $1" ;;
  esac
}

# Print the given target, else the one saved in .env, else the one the user chooses.
# Usage: resolve_target [TARGET]
resolve_target() {
  local target=${1:-}
  if [[ -z "$target" && -f "$ENV_FILE" ]]; then
    target=$(sed -n 's/^TARGET=//p' "$ENV_FILE") || error "Could not read $ENV_FILE"
  fi
  if [[ -z "$target" ]]; then
    target=$(choose_target)
  fi
  validate_target "$target"
  echo "$target"
}

# Persist the selected target only when .env does not already have a value.
save_target() {
  local target=$1 contents
  if [[ ! -e "$ENV_FILE" ]]; then
    printf 'TARGET=%s\n' "$target" >"$ENV_FILE" || error "Could not write $ENV_FILE"
    return
  fi
  grep -q '^TARGET=.' "$ENV_FILE" && return 0

  # Replace an empty setting, or append the new setting if the key is absent or commented out.
  # The sentinel preserves trailing newlines in the captured file.
  contents=$(awk -v target="$target" '
    /^TARGET=$/ { if (!saved) print "TARGET=" target; saved = 1; next }
    { print }
    END { if (!saved) print "TARGET=" target }
  ' "$ENV_FILE" && printf .) || error "Could not read $ENV_FILE"
  printf '%s' "${contents%.}" >"$ENV_FILE" || error "Could not write $ENV_FILE"
}

# Usage: run_phase PHASE [TARGET] [--step NAME]...
run_phase() {
  local phase=$1 target='' step phase_steps
  local steps=()
  shift

  while [[ $# -gt 0 ]]; do
    case $1 in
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

  target=$(resolve_target "$target")

  phase_steps=$(config_array "$target" "$phase")
  [[ -n "$phase_steps" ]] || error "No $phase steps for $target in scripts/targets.toml"
  if [[ ${#steps[@]} -eq 0 ]]; then
    while IFS= read -r step; do
      steps+=("$step")
    done <<<"$phase_steps"
  else
    # Keeps a --step from running, for example, a system step through sync.sh.
    for step in "${steps[@]}"; do
      grep -qxF -- "$step" <<<"$phase_steps" || error "$step is not a $phase step for $target"
    done
  fi

  info "Running $phase for $target on $OS"

  save_target "$target"

  for step in "${steps[@]}"; do
    run_step "$step"
  done

  success "$phase completed"
}
