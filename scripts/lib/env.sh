# shellcheck shell=bash

# Links point into ~/dotfiles, so one .env there holds the machine's settings for every checkout.
ENV_FILE=~/dotfiles/.env

# Print KEY's last value in $ENV_FILE without the CR that a Windows editor adds, or nothing.
# Usage: env_value KEY
env_value() {
  [[ ! -f "$ENV_FILE" ]] || sed -n $'s/\r$//; s/^'"$1"'=//p' "$ENV_FILE" | tail -n 1
}

# Succeed when KEY has a non-empty value in $ENV_FILE.
# Usage: env_set KEY
env_set() {
  [[ -n "$(env_value "$1")" ]]
}
