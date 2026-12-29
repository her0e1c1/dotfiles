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

@test "a shell without the binary skips my and leaves history and cd alone" {
  # shellcheck disable=SC2016
  printf '%s\n' \
    'cd "$HOME/visited"; echo "cd=$?"' \
    'declare -F my __my_after_cd __my_hook' \
    'alias copy cd vim git_worktree git_worktree_purge git_delete_remote_closed_branches f md 2>/dev/null' \
    'complete -p my 2>/dev/null || echo no-completion' \
    'bind -X; bind -s' |
    interactive
  cat shell.err
  run ! grep -E 'my is not built|No such file or directory|command not found' shell.err
  grep -Fx cd=0 shell.out
  grep -Fx no-completion shell.out
  run ! grep -F '"\em' shell.out
  run ! grep -E '^(my|__my_after_cd|__my_hook)$|^alias |__my_(insert_paths|select_history)' shell.out
  [[ $(grep -Fxc 'echo one' "$HISTFILE") == 2 ]]
  [[ ! -e .mydirs && ! -e .recent_files ]]
}

@test "a failed init skips shortcuts even with an unrelated my function" {
  mkdir "$checkout/my/bin"
  printf '%s\n' '#!/bin/sh' 'echo "touch partial"' 'exit 1' >"$checkout/my/bin/my"
  chmod +x "$checkout/my/bin/my"
  # shellcheck disable=SC2016
  run -0 --separate-stderr bash --noprofile --norc -ic '
    my() { touch ran; }
    source "$HOME/.config/shell/profile"
    ! alias vim
  '
  [[ ! -e partial && ! -e ran ]]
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

@test "the profile only initializes my from its own checkout, even in a nested shell" {
  mkdir "$HOME/venv" "$checkout/my/bin"
  printf '%s\n' '#!/bin/sh' 'touch ran' >"$HOME/venv/my"
  chmod +x "$HOME/venv/my"
  export PATH="$HOME/venv:$checkout/my/bin:$PATH"
  # shellcheck disable=SC2016
  run -0 bash -c 'source "$HOME/.config/shell/profile"; ! declare -F my'
  [[ ! -e ran ]]
  cp "$repo/my/bin/my" "$checkout/my/bin/"
  # shellcheck disable=SC2016
  run -0 bash -c 'my() { touch ran; }; source "$HOME/.config/shell/profile"; complete -p my'
  [[ ! -e ran ]]
}

@test "building my enables the integration in the next shell" {
  export repo checkout
  # shellcheck disable=SC2016
  printf '%s\n' \
    'mkdir "$checkout/my/bin" && cp "$repo/my/bin/my" "$checkout/my/bin/"' \
    'builtin cd "$HOME/visited"' \
    'declare -F my || echo no-wrapper' |
    interactive
  grep -Fx no-wrapper shell.out
  [[ ! -e .mydirs ]]
  # shellcheck disable=SC2016
  printf '%s\n' 'builtin cd "$HOME/visited"' 'complete -p my; bind -X' | interactive
  grep -F '__complete_my' shell.out
  grep -F '__my_insert_paths' shell.out
  grep -F '__my_select_history' shell.out
  [[ $(head -1 .mydirs) == "$HOME/visited" ]]
}
