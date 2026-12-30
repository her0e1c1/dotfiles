#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/my home" HISTFILE="$BATS_TEST_TMPDIR/history"
  export HOMEBREW_PREFIX="$HOME/empty"
  repo=$(realpath "$BATS_TEST_DIRNAME/../..")
  mkdir -p "$HOME/.config" "$HOME/visited" "$HOME/.local/bin"
  ln -s "$repo/home/.config/shell" "$HOME/.config/shell"
  printf '%s\n' 'echo one' 'echo one' >"$HISTFILE"
  cd -- "$HOME" || return
}

interactive() {
  bash --rcfile "$HOME/.config/shell/profile" -i >shell.out 2>shell.err
}

@test "a shell without the binary skips my and leaves history and cd alone" {
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cd "$HOME/visited"; echo "cd=$?"' \
    'declare -F my __my_cd __my_hook' \
    'alias copy cd vim git_worktree git_worktree_purge git_delete_remote_closed_branches f md 2>/dev/null' \
    'complete -p my 2>/dev/null || echo no-completion' \
    'bind -X; bind -s' |
    interactive
  cat shell.err
  run ! grep -E 'my is not built|No such file or directory|command not found' shell.err
  grep -Fx cd=0 shell.out
  grep -Fx no-completion shell.out
  run ! grep -F '"\em' shell.out
  run ! grep -E '^(my|__my_cd|__my_hook)$|^alias |my_readline' shell.out
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
  [[ ! -e .config/my/dirs && ! -e .config/my/files ]]
}

@test "Alt-g still moves up and restores the unfinished line without my" {
  printf '%s\n' 'cd visited' $'echo part\egial >line' exit | interactive
  [[ $(<line) == partial ]]
}

@test "a script that loads the profile without the binary prints nothing" {
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"'
  [[ -z $output ]]
}

@test "the profile only initializes the installed my even when a virtualenv shadows it" {
  mkdir "$HOME/venv"
  printf '%s\n' '#!/bin/sh' 'touch ran' >"$HOME/venv/my"
  chmod +x "$HOME/venv/my"
  export PATH="$HOME/venv:$HOME/.local/bin:$PATH"
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; ! declare -F my'
  [[ ! -e ran ]]
  cp "$repo/my/bin/my" "$HOME/.local/bin/"
  # shellcheck disable=SC2016
  run -0 bash -c 'my() { touch ran; }; source "$HOME/.config/shell/profile"
    [[ $(type -P my) == "$HOME/venv/my" && $__my_bin -ef "$HOME/.local/bin/my" ]] && complete -p my'
  [[ ! -e ran ]]
}

@test "installing my enables the integration in the next shell" {
  export repo
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cp "$repo/my/bin/my" "$HOME/.local/bin/"' \
    'builtin cd "$HOME/visited"' \
    'declare -F my || echo no-wrapper' |
    interactive
  grep -Fx no-wrapper shell.out
  [[ ! -e .config/my/dirs ]]
  # shellcheck disable=SC2016
  printf '%s\n' 'builtin cd "$HOME/visited"' 'complete -p my; bind -X' | interactive
  grep -F '__complete_my' shell.out
  grep -F 'my_readline path' shell.out
  grep -F 'my_readline hc pick --stdin' shell.out
  [[ $(head -1 .config/my/dirs) == "$HOME/visited" ]]
}
