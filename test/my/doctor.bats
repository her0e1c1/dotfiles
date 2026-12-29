#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/test home"
  export GIT_CONFIG_GLOBAL="$HOME/.gitconfig" GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/bin"
  cd "$BATS_TEST_TMPDIR" || return
  git config --global user.name Tester
  git config --global user.email test@example.org
  ln -s "$(command -v git)" "$HOME/bin/git"
  ln -s /usr/bin/true "$HOME/bin/fzf"
  ln -s /usr/bin/false "$HOME/bin/pbcopy"
}

doctor() {
  PATH="$HOME/bin" "$BATS_TEST_DIRNAME/../../my/bin/my" doctor "$@"
}

@test "my doctor runs without a profile or mise and accepts either clipboard command" {
  run -0 doctor
  [[ $output == "✅ fzf, clipboard command and global Git identity available" ]]
  mv "$HOME/bin/pbcopy" "$HOME/bin/clip.exe"
  run -0 doctor
}

@test "my doctor reports all missing tools and Git identity settings together" {
  rm "$HOME/bin/fzf" "$HOME/bin/pbcopy"
  git config --global --unset user.name
  git config --global --unset user.email
  run -1 doctor
  [[ $output == *"fzf is missing"* && $output == *"Clipboard unavailable"* ]]
  [[ $output == *"Missing global Git user.name"* && $output == *"Missing global Git user.email"* ]]
}

@test "my doctor rejects repair options before running checks" {
  run -2 doctor --fix
  [[ $output == "Error: unknown flag: --fix"* ]]
}
