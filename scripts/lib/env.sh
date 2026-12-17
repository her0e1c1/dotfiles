# shellcheck shell=bash

# Print KEY's last value in $ENV_FILE without the CR that a Windows editor adds, or nothing.
# Usage: env_value KEY
env_value() {
  local values
  [[ -f "$ENV_FILE" ]] || return 0
  values=$(sed -n $'s/\r$//; s/^'"$1"'=//p' "$ENV_FILE") || return 1
  [[ -z "$values" ]] || printf '%s\n' "${values##*$'\n'}"
}

# Succeed when KEY has a non-empty value in $ENV_FILE.
# Usage: env_set KEY
env_set() {
  local value
  value=$(env_value "$1") && [[ -n "$value" ]]
}
