#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp/delete"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/delete/mise.toml" "$HOME/dotfiles/gcp/delete/"
  printf '[tasks.sync]\nrun = "echo ran-sync"\n' >"$HOME/dotfiles/mise.toml"
  PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../home/.local/bin:$PATH"
  cd -- "$BATS_TEST_TMPDIR" || return
}

complete_line() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" 2>/dev/null
    COMP_LINE=$1 COMP_POINT=${#1} COMP_KEY=$2 COMP_TYPE=9
    split=${1//:/ : }
    read -r -a COMP_WORDS <<<"${split//=/ = }"
    if [[ ${COMP_WORDS[0]} == google_cloud_platform_delete ]]; then
      compopt() { echo "compopt $*"; }
    fi
    [[ $1 != *" " ]] || COMP_WORDS+=("")
    COMP_CWORD=$((${#COMP_WORDS[@]} - 1))
    read -r -a spec <<<"$(complete -p -- "${COMP_WORDS[0]}")"
    "${spec[-2]}" "${COMP_WORDS[0]}" "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}" | sed "s/ *$//"' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" "$1" "${2:-9}"
}

@test "Tab after gcp omits deletion tasks and tasks of the whole repository" {
  run -0 complete_line 'gcp '
  grep -Fxq sql-mysql-client <<<"$output"
  grep -Fxq build-trigger <<<"$output"
  grep -Fxq trigger <<<"$output"
  run ! grep -Exq 'sync|gcs-object|gcs-prefix|gcs-bucket|project|default-network|artifacts|pubsub|secretmanager|cloudrun' <<<"$output"
}

@test "Tab after the start of a name offers the tasks that start with it" {
  run -0 complete_line 'gcp sql-b'
  [[ $output == sql-backup ]]
  run -0 complete_line 'gcp sql-m'
  [[ $output == sql-mysql-client ]]
}

@test "Tab after a task and -- offers the options of that task" {
  run -0 complete_line 'gcp sql-backup --'
  diff -u <(printf '%s\n' --description --help --location) <(echo "$output")
  run -0 complete_line 'gcp gke-network --d'
  [[ $output == --dry-run ]]
  run -0 complete_line 'gcp audit --'
  diff -u <(printf '%s\n' --help --since) <(echo "$output")
}

stub_triggers() {
  export GCP_TARGET=dev
  mkdir -p "$HOME/dotfiles/gcp/scripts/cloudbuild"
  cat >"$HOME/dotfiles/gcp/scripts/cloudbuild/triggers.sh" <<'SH'
echo "$GCP_TARGET $*" >>"$HOME/calls"
[[ $PWD == "$HOME/dotfiles/gcp" ]] || exit 1
[[ -z ${FAIL_LOOKUP:-} ]] || exit 1
case $* in
"names show") echo disabled ;;
"names run") ;;
*) exit 1 ;;
esac
printf '%s\n' deploy-api deploy-web release
SH
}

@test "Tab offers trigger commands and run flags without listing triggers" {
  stub_triggers
  run -0 complete_line 'gcp trigger '
  [[ $output == $'list\nrun\nshow' ]]
  for line in 'gcp trigger run --' 'gcp trigger run deploy-api --'; do
    run -0 complete_line "$line"
    [[ $output == $'--branch\n--dry-run\n--help\n--sha\n--substitutions\n--tag' ]]
  done
  [[ ! -e $HOME/calls ]]
}

@test "Tab completes Cloud Build names for show and run, including after flags" {
  stub_triggers
  touch deploy-local
  run -0 complete_line 'gcp trigger show d'
  [[ $output == $'disabled\ndeploy-api\ndeploy-web' ]]
  run -0 complete_line 'gcp trigger run d'
  [[ $output == $'deploy-api\ndeploy-web' ]]
  run -0 complete_line 'gcp trigger run --dry-run --branch main --substitutions=_TAG=v1 rel'
  [[ $output == release ]]
  [[ $(<"$HOME/calls") == $'dev names show\ndev names run\ndev names run' ]]
}

@test "Shift-Tab filters matching trigger names with fzf" {
  stub_triggers
  mkdir -p "$HOME/bin"
  cat >"$HOME/bin/fzf" <<'SH'
#!/bin/bash
[[ $1 == --read0 ]] || exit 1
tr '\0' '\n' | sed -n '2p'
SH
  chmod +x "$HOME/bin/fzf"
  run -0 complete_line 'gcp trigger run dep' 90
  [[ $output == deploy-web ]]
}

@test "trigger completion never offers local paths for missing names or flag values" {
  stub_triggers
  touch local-file
  for line in 'gcp trigger show local' 'gcp trigger run local' 'gcp trigger run --tag ' 'gcp trigger run deploy-api --branch '; do
    run -0 complete_line "$line"
    [[ -z $output ]] || return 1
  done
  FAIL_LOOKUP=1 run -0 complete_line 'gcp trigger run '
  [[ -z $output ]]
  GCP_TARGET='' run -0 complete_line 'gcp trigger show '
  [[ -z $output ]]
}

@test "Tab after gcp target offers its commands and their options" {
  run -0 complete_line 'gcp target '
  diff -u <(printf '%s\n' add copy edit list rm) <(echo "$output")
  run -0 complete_line 'gcp target list --'
  diff -u <(printf '%s\n' --all --help) <(echo "$output")
  run -0 complete_line 'gcp target add x --'
  diff -u <(printf '%s\n' --help --project) <(echo "$output")
}

@test "Tab offers existing targets for use, copy, edit and rm" {
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  for command in use 'target copy' 'target edit' 'target rm'; do
    run -0 complete_line "gcp $command "
    diff -u <(printf '%s\n' foo-dev foo-prod) <(echo "$output")
    run -0 complete_line "gcp $command foo-p"
    [[ $output == foo-prod ]]
  done
}

@test "mise returns no completions for the new name in gcp target copy" {
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/dev.env" local-file
  run -0 complete_line 'gcp target copy dev '
  [[ -z $output ]]
}

@test "Tab offers only deletion tasks under google_cloud_platform_delete" {
  run -0 complete_line 'google_cloud_platform_delete '
  diff -u <(printf '%s\n' gcs-object gcs-prefix gcs-bucket project default-network artifacts pubsub secretmanager cloudrun) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete gcs-p'
  [[ $output == gcs-prefix ]]
  run -0 complete_line 'google_cloud_platform_delete --h'
  [[ $output == --help ]]
}

@test "Tab offers help but no target options for deletion tasks" {
  run -0 complete_line 'google_cloud_platform_delete sql-backup --'
  [[ -z $output ]]
  for task in gcs-object gcs-prefix gcs-bucket project default-network artifacts pubsub secretmanager cloudrun; do
    run -0 complete_line "google_cloud_platform_delete $task --t"
    [[ -z $output ]]
    run -0 complete_line "google_cloud_platform_delete $task --h"
    [[ $output == --help ]]
  done
}

@test "Tab offers --execute whenever a target is selected" {
  for args in project default-network artifacts pubsub secretmanager cloudrun 'gcs-object gs://bucket/key'; do
    GCP_TARGET=foo-dev run -0 complete_line "google_cloud_platform_delete $args --e"
    [[ $output == --execute ]]
    GCP_TARGET='' run -0 complete_line "google_cloud_platform_delete $args --e"
    [[ -z $output ]]
  done
}

@test "Tab offers --execute for target-only tasks when starting the first option" {
  export GCP_TARGET=dev
  for task in project default-network artifacts pubsub secretmanager cloudrun; do
    for args in '' 'g' '--execute --e'; do
      run -0 complete_line "google_cloud_platform_delete $task $args"
      [[ -z $output ]]
    done
  done
}

@test "Tab completes the gs:// scheme without a space and leaves resource names alone" {
  run -0 complete_line 'google_cloud_platform_delete gcs-object '
  [[ $output == $'compopt -o nospace\ngs://' ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object g'
  [[ $output == $'compopt -o nospace\ngs://' ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix gs:/'
  [[ $output == $'compopt -o nospace\n//' ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix gs://bucket/'
  [[ -z $output ]]
}

@test "Tab offers --execute only when starting an option after the Cloud Storage URI" {
  export GCP_TARGET=dev
  run -0 complete_line 'google_cloud_platform_delete gcs-object --e'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix gs://bucket/path/ '
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix gs://bucket/path/ --e'
  [[ $output == --execute ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object gs://bucket/day=1/a --e'
  [[ $output == --execute ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object gs://bucket/path/ --e'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix gs://bucket/a --e'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object gs://bucket/a --execute --e'
  [[ -z $output ]]
}

@test "Tab offers --execute for a bucket only after a literal root and an explicit option prefix" {
  export GCP_TARGET=stg
  run -0 complete_line 'google_cloud_platform_delete gcs-bucket gs://bucket '
  [[ -z $output ]]
  for uri in gs://my-bucket gs://my-bucket/; do
    run -0 complete_line "google_cloud_platform_delete gcs-bucket $uri --e"
    [[ $output == --execute ]]
  done
  for uri in gs:// gs://bucket/path/ gs://bucket// 'gs://bucket*'; do
    run -0 complete_line "google_cloud_platform_delete gcs-bucket $uri --e"
    [[ -z $output ]]
  done
}

@test "GCP completion supplies trigger names and run options to the snippet picker" {
  stub_triggers
  mkdir -p "$HOME/bin"
  ln -s "$BATS_TEST_DIRNAME/../../my/bin/my" "$HOME/bin/my"
  cat >"$HOME/bin/fzf" <<'SH'
#!/bin/bash
printf '%s\n' "$@" >>args
tr '\0' '\n' | tee records >>rows
echo >>rows
IFS= read -r choice <selections || exit 130
sed '1d' selections >rest && mv rest selections
printf '\0%s\0' "$choice"
SH
  chmod +x "$HOME/bin/fzf"
  touch local-file
  printf '%s\n' trigger run deploy-web >selections
  run -130 bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" <<'SH'
source "$1" 2>/dev/null
eval "$(my init bash)"
my s new gcp
SH
  [[ $(<"$HOME/calls") == 'dev names run' ]]
  grep -Fx deploy-api rows
  grep -Fx 'gcp trigger run deploy-web' args
  grep -Fx -- '--substitutions' records
  run ! grep -F local-file rows
}
