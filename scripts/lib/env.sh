# shellcheck shell=bash

ENV_FILE=~/dotfiles/.env

env_value() {
  [[ ! -f "$ENV_FILE" ]] || sed -n $'s/\r$//; s/^'"$1"'=//p' "$ENV_FILE" | tail -n 1
}

env_set() {
  [[ -n "$(env_value "$1")" ]]
}
