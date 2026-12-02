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
    [[ "$OS" == ubuntu || "$OS" == debian ]] || error "wsl requires Ubuntu or Debian"
    ;;
  '')
    error "Set TARGET to macos, macos-server, or wsl in .env or with ./scripts/install.sh <target>"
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

# Print the strings of an array in scripts/targets.toml, one per line.
# Usage: config_array SECTION KEY
config_array() {
  awk -v section="$1" -v key="$2" '
    /^\[/ { in_section = ($0 == "[" section "]"); in_array = 0; next }
    in_section && $1 == key && $2 == "=" { in_array = 1 }
    in_array && $0 !~ /^[[:space:]]*#/ {
      if (match($0, /"[^"]*"/)) print substr($0, RSTART + 1, RLENGTH - 2)
      if ($0 ~ /\]/) in_array = 0
    }
  ' "$SCRIPTS_DIR/targets.toml"
}

# Print the packages of a section, or fail when the list is empty.
# An empty list means targets.toml is malformed, because the parser prints nothing for a syntax slip.
# Usage: config_packages SECTION
config_packages() {
  local packages
  packages=$(config_array "$1" packages)
  [[ -n "$packages" ]] || error "No packages for $1 in scripts/targets.toml"
  echo "$packages"
}
