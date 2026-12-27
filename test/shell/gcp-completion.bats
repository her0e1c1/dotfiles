#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp/delete"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  ln -s "$BATS_TEST_DIRNAME/../../gcp/config.sh" "$HOME/dotfiles/gcp/config.sh"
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
  grep -Fxq sql-mysql <<<"$output"
  grep -Fxq cb <<<"$output"
  run ! grep -Exq 'sync|gcs-object|gcs-prefix|gcs-bucket|project|default-network|artifacts|pubsub|secretmanager' <<<"$output"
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

@test "Tab offers the options for add-target and the target names for edit-target" {
  run -0 complete_line 'gcp add-target foo --'
  diff -u <(printf '%s\n' --help --project) <(echo "$output")
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/foo-dev.toml" "$HOME/.config/gcp/foo-prod.toml"
  run -0 complete_line 'gcp edit-target foo-'
  diff -u <(printf '%s\n' foo-dev foo-prod) <(echo "$output")
}

@test "Tab offers presets only for the selected target, without printing other settings" {
  mkdir -p "$HOME/.config/gcp"
  printf '%s\n' 'project = "demo-project"' 'sql.password = "secret"' 'cb.api.trigger = "deploy-api"' 'cb.web.trigger = "deploy-web"' >"$HOME/.config/gcp/dev.toml"
  echo 'cb.worker.trigger = "deploy-worker"' >"$HOME/.config/gcp/prod.toml"
  GCP_TARGET=dev run -0 complete_line 'gcp cb trigger '
  diff -u <(printf '%s\n' api web) <(echo "$output")
  GCP_TARGET=prod run -0 complete_line 'gcp cb trigger wo'
  [[ $output == worker ]]
}

@test "Tab offers only deletion tasks under google_cloud_platform_delete" {
  run -0 complete_line 'google_cloud_platform_delete '
  diff -u <(printf '%s\n' gcs-object gcs-prefix gcs-bucket project default-network artifacts pubsub secretmanager) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete gcs-p'
  [[ $output == gcs-prefix ]]
  run -0 complete_line 'google_cloud_platform_delete --h'
  [[ $output == --help ]]
}

@test "Tab offers help but no target options for deletion tasks" {
  run -0 complete_line 'google_cloud_platform_delete sql-backup --'
  [[ -z $output ]]
  for task in gcs-object gcs-prefix gcs-bucket project default-network artifacts pubsub secretmanager; do
    run -0 complete_line "google_cloud_platform_delete $task --t"
    [[ -z $output ]]
    run -0 complete_line "google_cloud_platform_delete $task --h"
    [[ $output == --help ]]
  done
}

@test "Tab offers --execute whenever a target is selected" {
  for args in project default-network artifacts pubsub secretmanager 'gcs-object gs://bucket/key'; do
    GCP_TARGET=foo-dev run -0 complete_line "google_cloud_platform_delete $args --e"
    [[ $output == --execute ]]
    GCP_TARGET='' run -0 complete_line "google_cloud_platform_delete $args --e"
    [[ -z $output ]]
  done
}

@test "Tab offers --execute for target-only tasks when starting the first option" {
  export GCP_TARGET=dev
  for task in project default-network artifacts pubsub secretmanager; do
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
