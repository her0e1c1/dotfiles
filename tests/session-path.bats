#!/usr/bin/env bats

# Test that the commands of a session, such as gcp start, win over a tool that a project pins. The
# host's kubectl would reach another cluster. Real mise puts a stub first on PATH, so no test
# installs a tool.

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

setup() {
  unset SESSION_BIN
  # mise keeps its tools below the real home directory.
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../home/.config/shell" && pwd)" "$HOME/.config/shell"
  echo 'source ~/.config/shell/profile' >"$HOME/.bashrc"
  # The profile warns without a name.
  git config --global user.name tester
  cd -- "$BATS_TEST_TMPDIR" || return
  mkdir -p session project/bin other/bin
  local dir
  for dir in session project/bin other/bin; do
    printf '#!/bin/sh\necho %s\n' "$dir" >"$dir/kubectl"
    chmod +x "$dir/kubectl"
  done
  # mise puts these directories on PATH as it does those of a pinned tool.
  printf '[env]\n_.path = "bin"\n' | tee project/mise.toml >other/mise.toml
}

# Types the lines of standard input at a real prompt, where mise changes PATH after each cd, and
# prints what they print. A nested shell reads the lines after the one that starts it.
type_lines() {
  bash -i 2>/dev/null
}

@test "a project's kubectl wins outside a session" {
  run -0 type_lines <<'LINES'
builtin cd project
kubectl
LINES
  [[ $output == project/bin ]]
}

@test "the session's kubectl wins over a project's, also in a nested shell" {
  export SESSION_BIN="$PWD/session"
  run -0 type_lines <<'LINES'
kubectl
builtin cd project
kubectl
bash -i
kubectl
builtin cd ../other
kubectl
LINES
  diff -u <(printf '%s\n' session session session session) <(echo "$output")
}

@test "the session's kubectl wins when PATH already holds it before mise starts" {
  export SESSION_BIN="$PWD/session"
  PATH="$SESSION_BIN:$PATH" run -0 type_lines <<'LINES'
builtin cd project
kubectl
LINES
  [[ $output == session ]]
}

# direnv sets PATH like these lines do, in a hook that runs before the profile's.
@test "the session's kubectl wins after direnv puts a project first or restores an older PATH" {
  export SESSION_BIN="$PWD/session"
  run -0 type_lines <<'LINES'
older=${PATH//"$SESSION_BIN:"/}
PATH="$PWD/project/bin:$PATH"
kubectl
PATH="$PWD/other/bin:$older"
kubectl
LINES
  diff -u <(printf '%s\n' session session) <(echo "$output")
}
