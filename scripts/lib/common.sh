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
    error "Set TARGET to macos, macos-server, or wsl in .env or pass it to the script"
    ;;
  *)
    error "Invalid target (TARGET): $1. Expected macos, macos-server, or wsl"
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
    in_array {
      line = $0
      while (match(line, /"[^"]*"|#|\]/)) {
        token = substr(line, RSTART, RLENGTH)
        if (token == "#") break
        if (token == "]") {
          in_array = 0
          break
        }
        print substr(token, 2, length(token) - 2)
        line = substr(line, RSTART + RLENGTH)
      }
    }
  ' "$SCRIPTS_DIR/targets.toml"
}

# Print the packages of a section, or fail when there are none.
# The parser prints nothing for a syntax slip in targets.toml, so an empty list means a broken file.
# Usage: config_packages SECTION
config_packages() {
  local packages
  if ! packages=$(config_array "$1" packages) || [[ -z "$packages" ]]; then
    error "No packages for $1 in scripts/targets.toml"
  fi
  echo "$packages"
}
