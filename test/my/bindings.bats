#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HOMEBREW_PREFIX="$BATS_TEST_TMPDIR/empty"
  export HISTFILE="$HOME/.bash_history" TERM=dumb INPUTRC=/dev/null
  mkdir -p "$HOME/.config"
  ln -s "$BATS_TEST_DIRNAME/../../home/.config/shell" "$HOME/.config/shell"
  cd -- "$HOME" || return
}

interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
}

@test "Alt-m runs my commands and restores the unfinished line" {
  # shellcheck disable=SC2016
  printf '%s\n' 'my() { echo "$*" >>calls; }' \
    $'echo part\emgial >line' $'\emh' $'\emd' $'\emw' $'\emb' $'\emp' $'\eme' exit | interactive
  diff -u <(printf '%s\n' go 'go --here' 'go --dirty' worktree branch port env) calls
  [[ $(<line) == partial ]]
  run ! grep -E '^ *my ' "$HISTFILE"
}

@test "Alt-m ? lists the my shortcuts without running them" {
  printf '%s\n' 'my() { touch ran; }' $'\em?exit' | interactive
  grep -Fx 'Alt-m g  my go' shell.out
  grep -Fx 'Alt-m d  my go --dirty' shell.out
  [[ $(grep -c '^Alt-m ' shell.out) == 7 && ! -e ran ]]
}
