#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/history"
  export HOMEBREW_PREFIX="$HOME/empty"
  repo=$(realpath "$BATS_TEST_DIRNAME/../..")
  checkout="$(realpath "$BATS_TEST_TMPDIR")/my checkout"
  mkdir -p "$HOME/.config/shell" "$HOME/visited" "$checkout/my" "$checkout/home/.config/shell"
  cp "$repo"/home/.config/shell/{profile,completion.sh} "$checkout/home/.config/shell/"
  ln -s "$checkout/home/.config/shell/"{profile,completion.sh} "$HOME/.config/shell/"
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  cd -- "$HOME" || return
}

interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
}

@test "a shell without the binary says how to build it once, then stays quiet" {
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cd "$HOME/visited"; echo "cd=$?"' \
    'echo text >"$HOME/note"; EDITOR=true open_file "$HOME/note"; echo "open_file=$?"' \
    'complete -p my 2>/dev/null || echo no-completion' \
    'bind -X' |
    interactive
  cat shell.err
  [[ $(grep -c 'my is not built' shell.err) == 1 ]]
  grep -F "mise -C $(printf %q "$checkout") run my:build" shell.err
  run ! grep -F 'No such file or directory' shell.err
  grep -Fx cd=0 shell.out
  grep -Fx open_file=0 shell.out
  grep -Fx no-completion shell.out
  run ! grep -E '__my_(insert_paths|select_history)' shell.out
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
  [[ ! -e .mydirs && ! -e .recent_files ]]
}

@test "a shell without the binary still opens files with vim and copies with copy" {
  mkdir -p "$HOME/.local/bin"
  # shellcheck disable=SC2016
  printf '%s\n' '#!/bin/bash' 'cat >"$HOME/clipboard"' >"$HOME/.local/bin/pbcopy"
  chmod +x "$HOME/.local/bin/pbcopy"
  # shellcheck disable=SC2016
  printf '%s\n' \
    'EDITOR=echo; vim -R note; echo "vim=$?"' \
    'printf text | copy; echo "copy=$?"' |
    interactive
  grep -Fx -- '-R note' shell.out
  grep -Fx vim=0 shell.out
  grep -Fx copy=0 shell.out
  [[ $(cat "$HOME/clipboard") == text ]]
}

@test "a binary without init bash is treated as not built" {
  mkdir "$checkout/my/bin"
  # shellcheck disable=SC2016
  printf '%s\n' '#!/bin/bash' 'echo "unknown command \"$1\"" >&2' 'exit 2' >"$checkout/my/bin/my"
  chmod +x "$checkout/my/bin/my"
  # shellcheck disable=SC2016
  printf '%s\n' 'EDITOR=echo; vim note; echo "vim=$?"' | interactive
  [[ $(grep -c 'my is not built' shell.err) == 1 ]]
  run ! grep -F 'unknown command' shell.err
  grep -Fx note shell.out
  grep -Fx vim=0 shell.out
}

@test "a script that loads the profile without the binary prints nothing" {
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"'
  [[ -z $output ]]
}

@test "my itself fails and says how to build the binary" {
  # shellcheck disable=SC2016
  run -127 bash -c 'source "$HOME/.config/shell/profile"; my ch list'
  [[ $output == *"my is not built. Run: mise -C "*" run my:build" ]]
}

@test "an open shell records visits as soon as the binary is built" {
  export repo checkout
  # shellcheck disable=SC2016
  printf '%s\n' \
    'mkdir "$checkout/my/bin" && cp "$repo/my/bin/my" "$checkout/my/bin/"' \
    'builtin cd "$HOME/visited"' \
    'complete -p my; bind -X' |
    interactive
  grep -F '__complete_my' shell.out
  grep -F '__my_insert_paths' shell.out
  grep -F '__my_select_history' shell.out
  [[ $(head -1 .mydirs) == "$HOME/visited" ]]
}
