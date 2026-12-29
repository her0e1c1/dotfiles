#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  gcp="$BATS_TEST_DIRNAME/../../home/.local/bin/gcp"
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp" "$BATS_TEST_TMPDIR/elsewhere"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  printf '#!/bin/sh\npwd -P\nprintf "%%s\\n" "$@"\n' >"$HOME/dotfiles/gcp/run.sh"
  chmod +x "$HOME/dotfiles/gcp/run.sh"
  printf '[tasks.sync]\nrun = "echo ran-sync"\n' >"$HOME/dotfiles/mise.toml"
  cd -- "$BATS_TEST_TMPDIR/elsewhere" || return
}

@test "gcp runs a task of ~/dotfiles/gcp from another directory and passes its arguments on" {
  run -0 --separate-stderr "$gcp" build-trigger 'my trigger'
  diff -u - <(echo "$output") <<EOF2
$(cd -- "$HOME/dotfiles/gcp" && pwd -P)
bash
scripts/cloudbuild/trigger.sh
my trigger
EOF2
}

@test "gcp disables Docker hints and preserves the task error and exit code" {
  printf '#!/bin/sh\nprintenv DOCKER_CLI_HINTS\necho "task failed" >&2\nexit 7\n' >"$HOME/dotfiles/gcp/run.sh"
  DOCKER_CLI_HINTS=true run -7 --separate-stderr "$gcp" gke
  [[ $output == false ]]
  grep -Fx 'task failed' <<<"$stderr"
}

@test "gcp does not run a task of the whole repository" {
  run ! "$gcp" sync
  [[ $output != *ran-sync* ]]
}

@test "gcp without a task lists the tasks of gcp only" {
  run -0 --separate-stderr "$gcp"
  names=$(awk '{print $1}' <<<"$output")
  grep -Fxq sql-mysql-client <<<"$names"
  run ! grep -Fxq sql-mysql <<<"$names"
  run ! grep -Fxq sync <<<"$names"
}
