#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/test home"
  mkdir -p "$HOME/dotfiles" "$HOME/bin"
  cd "$BATS_TEST_TMPDIR" || return
  git config --global user.name Tester
  git config --global user.email test@example.org
  ln -s "$(command -v git)" "$HOME/bin/git"
  ln -s /usr/bin/true "$HOME/bin/fzf"
  ln -s /usr/bin/false "$HOME/bin/pbcopy"
  cat >"$HOME/bin/mise" <<'SH'
#!/bin/bash
echo "installation checked"
[[ $# == 4 && $1 == -C && $2 == "$HOME/dotfiles" && $3 == run && $4 == doctor ]] || exit 99
exit "${RESULT:-0}"
SH
  chmod +x "$HOME/bin/mise"
}

doctor() {
  # shellcheck disable=SC2016
  bash -c 'source "$0"
    PATH="$HOME/bin"
    __PROFILE_LOADED=${LOADED:-1}
    my doctor "$@"' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "my doctor checks the installed checkout from elsewhere and accepts either clipboard command" {
  run -0 doctor
  [[ $output == *"installation checked"* ]]
  mv "$HOME/bin/pbcopy" "$HOME/bin/clip.exe"
  run -0 doctor
}

@test "my doctor reports shell problems together and still runs the installation check" {
  rm "$HOME/bin/fzf" "$HOME/bin/pbcopy"
  git config --global --unset user.email
  LOADED=0 run -1 doctor
  [[ $output == *"profile stopped"* && $output == *"fzf is missing"* ]]
  [[ $output == *"Clipboard unavailable"* && $output == *"Missing global Git user.email"* ]]
  [[ $output == *"installation checked"* ]]
}

@test "my doctor propagates installation failures and diagnoses missing mise" {
  RESULT=42 run -42 doctor
  LOADED=0 RESULT=42 run -42 doctor
  [[ $output == *"profile stopped"* && $output == *"installation checked"* ]]
  rm "$HOME/bin/mise"
  run -1 doctor
  [[ $output == *"mise is missing"* ]]
}

@test "my doctor rejects repair options before running checks" {
  run -2 doctor --fix
  [[ $output == "Error: unknown flag: --fix"* ]]
}
