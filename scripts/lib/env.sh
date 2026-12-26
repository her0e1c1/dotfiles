# shellcheck shell=bash

ENV_FILE=~/dotfiles/.env

# Print KEY's last value in $ENV_FILE without the CR that a Windows editor adds, or nothing.
env_value() {
  [[ ! -f "$ENV_FILE" ]] || sed -n $'s/\r$//; s/^'"$1"'=//p' "$ENV_FILE" | tail -n 1
}

env_set() {
  [[ -n "$(env_value "$1")" ]]
}
