# shellcheck shell=bash

# Print KEY's last value in $ENV_FILE without the CR that a Windows editor adds, or nothing.
# Usage: env_value KEY
env_value() {
  [[ ! -f "$ENV_FILE" ]] || sed -n $'s/\r$//; s/^'"$1"'=//p' "$ENV_FILE" | tail -n 1
}

# Succeed when KEY is on in $ENV_FILE, the value that turns an optional feature on.
# Usage: env_on KEY
env_on() {
  [[ "$(env_value "$1")" == on ]]
}
