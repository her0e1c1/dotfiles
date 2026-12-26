#!/usr/bin/env bats

# Git ignores my/bin/my, so a checkout whose build failed has the profile without the binary.

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home" HISTFILE="$BATS_TEST_TMPDIR/history"
  # Do not load the host's bash-completion package.
  export HOMEBREW_PREFIX="$HOME/empty"
  repo=$(realpath "$BATS_TEST_DIRNAME/../..")
  checkout="$(realpath "$BATS_TEST_TMPDIR")/my checkout"
  mkdir -p "$HOME/.config/shell" "$HOME/visited" "$checkout/my" "$checkout/home/.config/shell"
  cp "$repo"/my/*.sh "$checkout/my/"
  cp "$repo"/home/.config/shell/{profile,completion.sh} "$checkout/home/.config/shell/"
  ln -s "$checkout/home/.config/shell/"{profile,completion.sh} "$HOME/.config/shell/"
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  cd -- "$HOME" || return
}

# Run the lines on stdin at the prompt of an interactive shell.
interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
}

@test "a shell without the binary says how to build it once, then stays quiet" {
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cdls "$HOME/visited"; echo "cdls=$?"' \
    'echo text >"$HOME/note"; EDITOR=true open_file "$HOME/note"; echo "open_file=$?"' \
    'COMP_WORDS=(my ""); COMP_CWORD=1; __complete_my; echo "choices=${#COMPREPLY[@]}"' |
    interactive
  cat shell.err
  [[ $(grep -c 'my is not built' shell.err) == 1 ]]
  grep -F "mise -C $(printf %q "$checkout") run my:build" shell.err
  run ! grep -F 'No such file or directory' shell.err
  grep -Fx cdls=0 shell.out
  grep -Fx open_file=0 shell.out
  grep -Fx choices=0 shell.out
  # Startup leaves the command history alone too.
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
  [[ ! -e .mydirs && ! -e .recent_files ]]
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
    'builtin cd "$HOME/visited"' |
    interactive
  [[ $(head -1 .mydirs) == "$HOME/visited" ]]
}
