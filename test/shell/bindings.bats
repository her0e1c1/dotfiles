#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load profile

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HOMEBREW_PREFIX="$BATS_TEST_TMPDIR/empty"
  export HISTFILE="$HOME/.bash_history" TERM=dumb INPUTRC=/dev/null
  setup_my_profile
  cd -- "$HOME" || return
}

interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
}

@test "Alt-m runs my commands and restores the unfinished line" {
  # shellcheck disable=SC2016
  printf '%s\n' 'my() { echo "$*" >>calls; }' \
    $'echo part\emgial >line' $'\emh' $'\emd' $'\emw' $'\emb' $'\emp' $'\eme' $'\emt' exit | interactive
  diff -u <(printf '%s\n' go 'go --here' 'go --dirty' worktree branch port env tmux) calls
  [[ $(<line) == partial ]]
  run ! grep -E '^ *my ' "$HISTFILE"
}

@test "Alt-m ? lists the my shortcuts without running them" {
  printf '%s\n' 'my() { touch ran; }' $'\em?exit' | interactive
  grep -Fx 'Alt-m g  my go' shell.out
  grep -Fx 'Alt-m d  my go --dirty' shell.out
  grep -Fx 'Alt-m t  my tmux' shell.out
  grep -Fx 'Alt-m u  my url --insert' shell.out
  grep -Fx 'Alt-m r  my snippet --insert' shell.out
  [[ $(grep -c '^Alt-m ' shell.out) == 10 && ! -e ran ]]
}

@test "Alt-m r passes the line and cursor to the snippet picker, including an empty line" {
  # shellcheck disable=SC2016
  printf '%s\n' 'my() { printf "<%s>" "$@" "$READLINE_LINE" "$READLINE_POINT" >>calls; }' \
    $'\emrecho word\x02\emr\x05 >line' exit | interactive
  [[ $(<calls) == '<snippet><--insert><><0><snippet><--insert><echo word><8>' ]]
  [[ $(<line) == word ]]
}

@test "Alt-s and Alt-Shift-s switch sessions without losing the line and t forwards tmux actions" {
  # shellcheck disable=SC2016
  printf '%s\n' 'my() { echo "$*" >>calls; }' $'echo part\es\eSial >line' \
    't' 't add feat/login' 't restore' exit | interactive
  diff -u <(printf '%s\n' 'tmux --elsewhere' 'tmux --here --worktree' tmux 'tmux add feat/login' 'tmux restore') calls
  [[ $(<line) == partial ]]
}

@test "Alt-m u inserts each URL as a literal argument and preserves text after the cursor" {
  unset TMUX GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  git init -q
  cat >.local/bin/fzf <<'SH'
#!/bin/bash
cat >/dev/null
printf '\0'
tr '\n' '\0' <selection
SH
  chmod +x .local/bin/fzf
  # shellcheck disable=SC2016
  printf '%s\n' 'https://example.org/?q=$(touch$IFS$PWD/ran)&page=2' 'http://localhost:3000/abc#top' >selection
  printf '%s\n' \
    $'>line printf "%s\\n" before x\x02\emuafter ' exit | interactive
  {
    echo before
    cat selection
    printf '%s\n' after x
  } >expected
  diff -u expected line
  [[ ! -e ran ]]
}

@test "cancelling Alt-m u preserves the input and cursor" {
  printf '%s\n' '__my_bin=false' $'echo part\emuial >line' exit | interactive
  [[ $(<line) == partial ]]
}

@test "Alt-w, Alt-o and Alt-d run my commands and restore the unfinished line" {
  # shellcheck disable=SC2016
  printf '%s\n' 'my() { echo "$*" >>calls; }' $'echo part\ew\eo\edial >line' exit | interactive
  diff -u <(printf '%s\n' 'docker shell' 'hf open' 'hd cd') calls
  [[ $(<line) == partial ]]
}

@test "Ctrl-T inserts the picked path and Ctrl-R replaces the line with the picked command" {
  printf '%s\n' '#!/bin/bash' 'cat selection' >.local/bin/fzf
  chmod +x .local/bin/fzf
  printf 'my file\0' >selection
  printf '%s\n' $'touch \x14' exit | interactive
  [[ -f 'my file' ]]
  printf '%s\n' $'echo 日本語 fiX\x02\x14after\x05 >line' exit | interactive
  [[ $(<line) == '日本語 my file afterX' ]]
  printf 'touch recalled\0' >selection
  echo 'touch recalled' >"$HISTFILE"
  printf '%s\n' $'touch typed\x12' exit | interactive
  [[ -e recalled && ! -e typed ]]
}
