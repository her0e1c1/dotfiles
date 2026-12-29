#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  mkdir -p "$HOME"
  cd -- "$HOME" || return
}

picker() {
  mkdir -p bin
  printf '%s\n' '#!/bin/bash' "$1" >bin/fzf
  chmod +x bin/fzf
}

type_keys() {
  # shellcheck disable=SC2016
  printf '%s\n' 'eval "$(my init bash)"' "$1" >rc
  printf '%s\n' "${@:2}" exit |
    HISTFILE="$HOME/history" INPUTRC=/dev/null TERM=dumb bash --rcfile rc -i >shell.out 2>shell.err
}

@test "my init accepts only bash and prints valid shell code" {
  run -2 my init
  run -2 my init zsh
  run -2 my init bash extra
  run -0 --separate-stderr my init bash
  [[ -z $stderr ]]
  bash -n <<<"$output"
}

@test "init pins its executable across directory changes without evaluating the checkout name" {
  # shellcheck disable=SC2016
  local checkout="a'b "'$(touch ran)'
  mkdir "$checkout"
  cp "$(type -P my)" "$checkout/my"
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    PATH=/bin:/usr/bin
    eval "$("$1/my" init bash)"
    cd /
    my --help
  ' bash "$checkout"
  [[ $output == *"Usage:"* && ! -e ran ]]
}

@test "a second init keeps one directory hook and the existing prompt command" {
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -ic '
    PROMPT_COMMAND=previous
    eval "$(my init bash)"
    eval "$(my init bash)"
    printf "%s" "$PROMPT_COMMAND"
  '
  [[ $output == '__my_hook;previous' ]]
}

@test "interactive init adds only the Ctrl-R and Alt-m u bindings and leaves aliases and history alone" {
  export HISTFILE="$HOME/history" INPUTRC=/dev/null
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -eic '
    settings() { alias; bind -X; bind -s; bind -p; }
    settings >before
    __PROFILE_LOADED=0
    eval "$(my init bash)"
    settings >after
    [[ -z $(declare -F copy) ]]
  '
  diff -u <(printf '%s\n' '"\C-r"' '"\emu"') <(diff before after | sed -nE 's/^> ("[^"]+").*/\1/p')
  diff -u <(echo '"\C-r": reverse-search-history') <(diff before after | sed -n 's/^< //p')
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
}

@test "Ctrl-R and Alt-m u work with only the init line" {
  picker 'cat selection'
  echo 'touch recalled' >"$HOME/history"
  printf 'touch recalled\0' >selection
  type_keys '' $'touch typed\x12'
  [[ -e recalled && ! -e typed ]]
  git init -q
  echo https://example.org/docs >links
  printf '\0https://example.org/docs\0' >selection
  type_keys '' $'echo \emu>inserted'
  [[ $(<inserted) == https://example.org/docs ]]
}

@test "a bind after the init line overrides the default keys" {
  picker 'touch picked'
  echo 'touch recalled' >"$HOME/history"
  type_keys $'bind \'"\\C-r": reverse-search-history\'\nbind \'"\\emu": "mine"\'' \
    $'\x12recalled\n' $'echo \emu >inserted'
  [[ -e recalled && $(<inserted) == mine && ! -e picked ]]
}

@test "noninteractive init leaves the prompt and key bindings alone" {
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -ec '
    PROMPT_COMMAND=previous
    eval "$(my init bash)"
    [[ $PROMPT_COMMAND == previous ]]
    bind -X
  '
  [[ -z $output ]]
}

@test "standalone navigation prints a literal path while initialized Bash enters it without the profile" {
  # shellcheck disable=SC2016
  local dir="$HOME/"'$(touch ran)'
  mkdir "$dir" bin
  printf '%s\n' "$dir" >.mydirs
  printf '%s\n' '#!/bin/bash' 'cat' >bin/fzf
  chmod +x bin/fzf
  run -0 my hd cd
  [[ $output == "$dir" ]]
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec 'eval "$(my init bash)"; my hd cd; pwd'
  [[ $output == "$dir" && ! -e ran ]]
}
