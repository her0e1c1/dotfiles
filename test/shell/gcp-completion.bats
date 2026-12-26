#!/usr/bin/env bats

# Test Tab completion of the gcp command with real mise. A copy of the tasks stands in for
# ~/dotfiles/gcp, and no test runs a task.

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

setup() {
  # mise keeps its tools below the real home directory.
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp/delete"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/delete/mise.toml" "$HOME/dotfiles/gcp/delete/"
  # A task of the whole repository, which Tab must not offer.
  printf '[tasks.sync]\nrun = "echo ran-sync"\n' >"$HOME/dotfiles/mise.toml"
  PATH="$BATS_TEST_DIRNAME/../../home/.local/bin:$PATH"
  cd -- "$BATS_TEST_TMPDIR" || return
}

# Prints one line for each word that Tab offers at the end of the command line $1.
complete_line() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" 2>/dev/null
    COMP_LINE=$1 COMP_POINT=${#1} COMP_KEY=9 COMP_TYPE=9
    read -r -a COMP_WORDS <<<"$1"
    [[ $1 != *" " ]] || COMP_WORDS+=("")
    COMP_CWORD=$((${#COMP_WORDS[@]} - 1))
    __complete_gcp gcp "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}" | sed "s/ *$//"' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" "$1"
}

@test "Tab after gcp omits deletion tasks and tasks of the whole repository" {
  run -0 complete_line 'gcp '
  grep -Fxq sql-mysql <<<"$output"
  grep -Fxq build-trigger <<<"$output"
  run ! grep -Exq 'sync|gcs-object|gcs-prefix' <<<"$output"
}

@test "Tab after the start of a name offers the tasks that start with it" {
  run -0 complete_line 'gcp sql-b'
  [[ $output == sql-backup ]]
}

@test "Tab after a task and -- offers the options of that task" {
  run -0 complete_line 'gcp sql-backup --'
  diff -u <(printf '%s\n' --description --help --location) <(echo "$output")
  run -0 complete_line 'gcp gke-network --d'
  [[ $output == --dry-run ]]
}

@test "Tab offers the options and environments for add-target and the target names for edit-target" {
  run -0 complete_line 'gcp add-target foo --'
  diff -u <(printf '%s\n' --env --help --project) <(echo "$output")
  run -0 complete_line 'gcp add-target foo --env '
  diff -u <(printf '%s\n' dev prd pro prod production staging stg) <(sort <<<"$output")
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  run -0 complete_line 'gcp edit-target foo-'
  diff -u <(printf '%s\n' foo-dev foo-prod) <(echo "$output")
}
