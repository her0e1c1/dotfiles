#!/usr/bin/env bash

setup_my_profile() {
  mkdir -p "$HOME/.config" "$HOME/.local/bin"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell" "$HOME/.config/shell"
  ln -s "$BATS_TEST_DIRNAME/../../my/bin/my" "$HOME/.local/bin/my"
}
