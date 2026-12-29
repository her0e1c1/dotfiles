#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  mkdir -p "$HOME/bin" "$HOME/work dir"
  cd -- "$HOME" || return
}

@test "my cd picks another visited directory and leaves Bash in place on cancellation" {
  printf '%s\n' "$HOME" "$HOME/missing" "$HOME/work dir" >.mydirs
  printf '%s\n' '#!/bin/bash' 'cat >choices' '[[ -e cancel ]] && exit 130' 'cat choices' >bin/fzf
  chmod +x bin/fzf
  run -0 my cd
  [[ $output == "$HOME/work dir" && $(<choices) == "$HOME/work dir" ]]

  eval "$(my init bash)"
  touch cancel
  local result=0
  my cd || result=$?
  [[ $result == 130 && $PWD == "$HOME" ]]
  rm cancel
  my cd
  [[ $PWD == "$HOME/work dir" ]]
}

@test "my cd enters a literal path in Bash and supports .. and - without history" {
  # shellcheck disable=SC2016
  local dir="-a'b "'$(touch ran)'
  mkdir -- "$dir"
  eval "$(my init bash)"
  my cd -- "$dir"
  [[ $PWD == "$HOME/$dir" && ! -e $HOME/ran ]]
  my cd ..
  [[ $PWD == "$HOME" ]]
  my cd -
  [[ $PWD == "$HOME/$dir" ]]
}

@test "my cd rejects extra arguments and a missing path stops an && chain" {
  eval "$(my init bash)"
  run -2 my cd bin extra
  [[ $output == *"my cd [--] [directory]"* ]]
  if my cd missing && touch continued; then
    return 1
  fi
  [[ $PWD == "$HOME" && ! -e continued ]]
}

@test "standalone my cd prints the destination and rejects invalid directories" {
  run -0 my cd 'work dir'
  [[ $output == "$HOME/work dir" ]]
  OLDPWD="$HOME/bin" run -0 my cd -
  [[ $output == "$HOME/bin" ]]
  unset OLDPWD
  run -1 my cd -
  [[ $output == *OLDPWD* ]]
  touch file
  run -1 my cd file
  run -1 my cd missing
  run -1 my cd ""
}

@test "standalone my cd checks the same logical path it prints through a symlink" {
  mkdir -p nested/child nested/other
  ln -s nested/child link
  run -0 my cd link/../bin
  [[ $output == "$HOME/bin" ]]
  run -1 my cd link/../other
}
