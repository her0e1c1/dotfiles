#!/usr/bin/env bats
# mise runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Run the gcp command from a directory outside the repository. A copy of the tasks with a stub
# launcher stands in for ~/dotfiles/gcp, so no test starts a container or reaches Google Cloud.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  gcp="$BATS_TEST_DIRNAME/../../home/.local/bin/gcp"
  # mise keeps its tools below the real home directory.
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp" "$BATS_TEST_TMPDIR/elsewhere"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  # The stub prints the directory it runs in and then one argument per line.
  printf '#!/bin/sh\npwd -P\nprintf "%%s\\n" "$@"\n' >"$HOME/dotfiles/gcp/run.sh"
  chmod +x "$HOME/dotfiles/gcp/run.sh"
  # A task of the whole repository, which the gcp command must not run.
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

@test "gcp returns the exit code of the task" {
  printf '#!/bin/sh\nexit 7\n' >"$HOME/dotfiles/gcp/run.sh"
  run -7 --separate-stderr "$gcp" gke
}

@test "gcp does not run a task of the whole repository" {
  run ! "$gcp" sync
  [[ $output != *ran-sync* ]]
}

@test "gcp without a task lists the tasks of gcp only" {
  run -0 --separate-stderr "$gcp"
  names=$(awk '{print $1}' <<<"$output")
  grep -Fxq sql-mysql <<<"$names"
  run ! grep -Fxq sync <<<"$names"
}
