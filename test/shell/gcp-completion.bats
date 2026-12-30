#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp/delete"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/delete/mise.toml" "$HOME/dotfiles/gcp/delete/"
  printf '[tasks.sync]\nrun = "echo ran-sync"\n' >"$HOME/dotfiles/mise.toml"
  PATH="$BATS_TEST_DIRNAME/../../home/.local/bin:$PATH"
  cd -- "$BATS_TEST_TMPDIR" || return
}

complete_line() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" 2>/dev/null
    COMP_LINE=$1 COMP_POINT=${#1} COMP_KEY=9 COMP_TYPE=9
    split=${1//:/ : }
    read -r -a COMP_WORDS <<<"${split//=/ = }"
    if [[ ${COMP_WORDS[0]} == google_cloud_platform_delete ]]; then
      compopt() { echo "compopt $*"; }
    elif [[ ${COMP_WORDS[1]} == build-trigger ]]; then
      compopt() { echo "$*" >>compopts; }
    fi
    [[ $1 != *" " ]] || COMP_WORDS+=("")
    COMP_CWORD=$((${#COMP_WORDS[@]} - 1))
    read -r -a spec <<<"$(complete -p -- "${COMP_WORDS[0]}")"
    "${spec[-2]}" "${COMP_WORDS[0]}" "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}" | sed "s/ *$//"' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" "$1"
}

@test "Tab after gcp omits deletion tasks and tasks of the whole repository" {
  run -0 complete_line 'gcp '
  grep -Fxq sql-mysql-client <<<"$output"
  grep -Fxq build-trigger <<<"$output"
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
}

stub_triggers() {
  export GCP_TARGET=dev DEFAULT_LOCATION=ignored
  mkdir -p "$HOME/bin"
  PATH="$HOME/bin:$PATH"
  cat >"$HOME/dotfiles/gcp/run.sh" <<'SH'
#!/bin/bash
echo "$GCP_TARGET" >>targets
export DEFAULT_LOCATION=asia-northeast1
exec "$@"
SH
  cat >"$HOME/bin/gcloud" <<'SH'
#!/bin/bash
cat >>stdin
echo "$*" >>calls
echo warning >&2
printf '%s\n' "${TRIGGERS-$'deploy-api\ndeploy-web\nrelease'}"
exit "${LIST_EXIT:-0}"
SH
  chmod +x "$HOME/dotfiles/gcp/run.sh" "$HOME/bin/gcloud"
  touch deploy-local
}

@test "Tab completes trigger names in the selected target and region, including after substitutions" {
  stub_triggers
  run -0 complete_line 'gcp build-trigger dep' <<<"typed keys"
  [[ $output == $'deploy-api\ndeploy-web' ]]
  [[ $(<targets) == dev && ! -s stdin ]]
  [[ $(<calls) == 'builds triggers list --region asia-northeast1 --sort-by=name --format=value(name) --quiet' ]]
  run -0 complete_line 'gcp build-trigger --substitutions=_TAG=v1 rel'
  [[ $output == release ]]
  run -0 complete_line 'gcp build-trigger --substitutions _TAG=v1 deploy-w'
  [[ $output == deploy-web ]]
}

@test "Tab never falls back to files when a trigger is unavailable" {
  stub_triggers
  GCP_TARGET='' run -0 complete_line 'gcp build-trigger '
  [[ -z $output && ! -e targets ]]
  grep -Fx '+o default' compopts
  TRIGGERS='' run -0 complete_line 'gcp build-trigger '
  [[ -z $output ]]
  LIST_EXIT=1 run -0 complete_line 'gcp build-trigger '
  [[ -z $output ]]
  run -0 complete_line 'gcp build-trigger deploy-l'
  [[ -z $output ]]
}

@test "Tab skips the trigger lookup for flags, substitution values and a completed trigger" {
  stub_triggers
  run -0 complete_line 'gcp build-trigger --'
  [[ $output == $'--help\n--substitutions' ]]
  run -0 complete_line 'gcp build-trigger deploy-api '
  [[ $output == --substitutions ]]
  for args in '--substitutions ' '--substitutions=_TAG=' 'deploy-api --substitutions ' 'deploy-api --substitutions=_TAG=v1 '; do
    run -0 complete_line "gcp build-trigger $args"
    [[ -z $output ]]
  done
  [[ ! -e targets ]]
}

@test "Tab after gcp target offers its commands and their options" {
  run -0 complete_line 'gcp target '
  diff -u <(printf '%s\n' add edit list rm) <(echo "$output")
  run -0 complete_line 'gcp target list --'
  diff -u <(printf '%s\n' --all --help) <(echo "$output")
  run -0 complete_line 'gcp target add x --'
  diff -u <(printf '%s\n' --help --project) <(echo "$output")
}

@test "Tab after gcp use, gcp target edit and gcp target rm offers the target names" {
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  for command in use 'target edit' 'target rm'; do
    run -0 complete_line "gcp $command "
    diff -u <(printf '%s\n' foo-dev foo-prod) <(echo "$output")
    run -0 complete_line "gcp $command foo-p"
    [[ $output == foo-prod ]]
  done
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
