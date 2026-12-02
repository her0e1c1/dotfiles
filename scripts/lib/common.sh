# shellcheck shell=bash

# Shared by the installer concerns in this directory.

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

error() {
  echo "❌ Error: $1" >&2
  exit 1
}

success() {
  echo "✅ $1"
}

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
    error "Set TARGET to macos, macos-server, or wsl in .env or with TARGET=... ./scripts/install.sh"
    ;;
  *)
    error "Invalid target: $1. Expected macos, macos-server, or wsl"
    ;;
  esac
}

# macos and macos-server cannot be told apart, so ask. WSL is the only other target.
choose_target() {
  if [[ "$OS" != macos ]]; then
    echo wsl
    return
  fi
  local target
  # Prompt on the terminal because stdout is captured and stdin may be a pipe.
  echo "Choose the target:" >/dev/tty
  select target in macos macos-server; do
    [[ -n "$target" ]] && break
  done </dev/tty >/dev/tty
  echo "$target"
}
