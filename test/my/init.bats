#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  mkdir -p "$HOME"
  cd -- "$HOME" || return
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

@test "interactive init leaves aliases, key bindings and history to the profile" {
  export HISTFILE="$HOME/history"
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -eic '
    settings() { alias; bind -X; bind -s; }
    before=$(settings)
    __PROFILE_LOADED=0
    eval "$(my init bash)"
    [[ $(settings) == "$before" && -z $(declare -F copy) ]]
  '
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
}

@test "noninteractive init leaves the prompt alone" {
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    PROMPT_COMMAND=previous
    eval "$(my init bash)"
    [[ $PROMPT_COMMAND == previous ]]
  '
}

@test "standalone navigation prints a literal path and initialized Bash enters it without calling cd or cdls functions" {
  # shellcheck disable=SC2016
  local dir="$HOME/"'$(touch ran)'
  mkdir "$dir" bin
  printf '%s\n' "$dir" >.mydirs
  printf '%s\n' '#!/bin/bash' 'cat' >bin/fzf
  chmod +x bin/fzf
  run -0 my hd cd
  [[ $output == "$dir" ]]
  # shellcheck disable=SC2016
  run -0 bash --noprofile --norc -ec '
    cd() { return 41; }
    cdls() { return 42; }
    eval "$(my init bash)"
    my hd cd
    pwd
  '
  [[ $output == "$dir" && ! -e ran ]]
}
