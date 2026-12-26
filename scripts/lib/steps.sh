# shellcheck shell=bash
# shellcheck source-path=SCRIPTDIR

# Shared by install.sh, sync.sh, system.sh, and upgrade.sh, which each run the steps of one phase, and by doctor.sh.

DOTFILES_DIR=~/dotfiles
SCRIPTS_DIR="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"

# shellcheck source=common.sh
source "$SCRIPTS_DIR/lib/common.sh"

# Each phase sets up the account that runs it, so stop before any step writes a file if that is
# root. The steps that need administrator rights run sudo themselves.
((EUID != 0)) || error "Run this as the user to set up, not as root or with sudo"

# shellcheck source=env.sh
source "$SCRIPTS_DIR/lib/env.sh"
# shellcheck source=links.sh
source "$SCRIPTS_DIR/lib/links.sh"
# shellcheck source=packages.sh
source "$SCRIPTS_DIR/lib/packages.sh"
# shellcheck source=vscode.sh
source "$SCRIPTS_DIR/lib/vscode.sh"
# shellcheck source=shell.sh
source "$SCRIPTS_DIR/lib/shell.sh"
# shellcheck source=hostname.sh
source "$SCRIPTS_DIR/lib/hostname.sh"
# shellcheck source=repositories.sh
source "$SCRIPTS_DIR/lib/repositories.sh"
# shellcheck source=neovim.sh
source "$SCRIPTS_DIR/lib/neovim.sh"
# shellcheck source=auto-sync-agent.sh
source "$SCRIPTS_DIR/lib/auto-sync-agent.sh"

run_step() {
  case $1 in
  dotfiles) install_dotfiles ;;
  mise-tools) install_mise_tools ;;
  my) mise -C "$DOTFILES_DIR" run my:build ;;
  npm) install_npm_packages ;;
  brew) install_brew_packages ;;
  cask) install_brew_casks ;;
  apt) install_apt_packages ;;
  claude-plugins) bash "$SCRIPTS_DIR/claude-plugins.sh" install ;;
  gh-extensions) bash "$SCRIPTS_DIR/gh-extensions.sh" install ;;
  vscode) install_vscode_settings ;;
  shell) configure_shell ;;
  macos) bash "$SCRIPTS_DIR/macos.sh" "$2" ;;
  hostname) configure_hostname ;;
  macos-server) bash "$SCRIPTS_DIR/macos-server.sh" ;;
  repositories) sync_repositories ;;
  neovim) sync_neovim ;;
  auto-sync) sync_auto_sync ;;
  *) error "Unknown step in scripts/targets.toml: $1" ;;
  esac
}

# The upgrade phase only updates what is installed, so a step that only adds things has no entry.
upgrade_step() {
  case $1 in
  brew) upgrade_brew_packages ;;
  apt) upgrade_apt_packages ;;
  claude-plugins) bash "$SCRIPTS_DIR/claude-plugins.sh" upgrade ;;
  gh-extensions) bash "$SCRIPTS_DIR/gh-extensions.sh" upgrade ;;
  *) error "No upgrade for the step in scripts/targets.toml: $1" ;;
  esac
}

# Print the given target, else the one saved in .env, else the one the user chooses.
# Usage: resolve_target [TARGET]
resolve_target() {
  local target=${1:-}
  if [[ -z "$target" ]]; then
    target=$(env_value TARGET) || error "Could not read $ENV_FILE"
  fi
  if [[ -z "$target" ]]; then
    target=$(choose_target)
  fi
  validate_target "$target"
  echo "$target"
}

# Print FILE with TARGET as the value of its last TARGET line, which env_value reads, or in a new line.
# Usage: with_target TARGET FILE
with_target() {
  local line
  line=$(awk '/^TARGET=/ { line = NR } END { print line }' "$2") || return
  if [[ -n "$line" ]]; then
    sed "${line}s/^TARGET=[^"$'\r'"]*/TARGET=$1/" "$2"
  else
    cat "$2" && { [[ -z "$(tail -c1 "$2")" ]] || echo; } && echo "TARGET=$1"
  fi
}

# Save the target in .env, so that later runs without a target use it.
save_target() {
  local saved file tmp=''
  saved=$(env_value TARGET)
  [[ "$saved" != "$1" ]] || return 0
  touch "$ENV_FILE" || error "Could not write $ENV_FILE"
  # mv would replace a linked .env, so write next to the file that it points to.
  file=$(readlink -f "$ENV_FILE") || error "Could not read $ENV_FILE"
  # Move a finished copy into place, so that a failed write keeps .env. cp -p keeps the mode.
  if ! { tmp=$(mktemp "$file.XXXXXX") && cp -p "$file" "$tmp" && with_target "$1" "$file" >"$tmp" && mv "$tmp" "$file"; }; then
    rm -f "$tmp"
    error "Could not write $ENV_FILE"
  fi
  [[ -z "$saved" ]] || info "Saved TARGET=$1"
}

# Run every step in a process of its own, then fail and name the steps that failed.
# Usage: run_independent_steps RUNNER TARGET STEP...
run_independent_steps() {
  local step status failed=''
  # Bootstrap runs before the shell profile adds Homebrew and npm executables.
  PATH="$PATH:/opt/homebrew/bin:/usr/local/bin:$HOME/.local/bin"
  # A command that handles Ctrl-C itself exits like a failed one, so stop here.
  trap 'exit 130' INT
  for step in "${@:3}"; do
    # Bash ignores set -e inside a command on the left of ||, so read the status afterwards.
    set +e
    (
      set -e
      "$1" "$step" "$2"
    )
    status=$?
    set -e
    ((status == 0)) || failed+=" $step"
  done
  [[ -z "$failed" ]] || error "Failed steps:$failed"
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
  # The system phase runs last, so check its hostname before any phase changes the machine.
  config_array "$target" system | grep -qxF hostname && check_local_hostname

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

  case $phase in
  sync) run_independent_steps run_step "$target" "${steps[@]}" ;;
  upgrade) run_independent_steps upgrade_step "$target" "${steps[@]}" ;;
  *)
    # Stop at the first failure, because cask, for example, needs the brew that the step before adds.
    for step in "${steps[@]}"; do
      run_step "$step" "$target"
    done
    ;;
  esac

  success "$phase completed"
}
