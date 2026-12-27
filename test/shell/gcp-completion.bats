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
  grep -Fxq build-trigger <<<"$output"
  run ! grep -Exq 'sync|gcs-object|gcs-prefix|gcs-bucket|project|default-network' <<<"$output"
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
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  run -0 complete_line 'gcp edit-target foo-'
  diff -u <(printf '%s\n' foo-dev foo-prod) <(echo "$output")
}

@test "Tab offers only deletion tasks under google_cloud_platform_delete" {
  run -0 complete_line 'google_cloud_platform_delete '
  diff -u <(printf '%s\n' gcs-object gcs-prefix gcs-bucket project default-network) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete gcs-p'
  [[ $output == gcs-prefix ]]
  run -0 complete_line 'google_cloud_platform_delete --h'
  [[ $output == --help ]]
}

@test "Tab requires a deletion task and --target before offering local target names" {
  run -0 complete_line 'google_cloud_platform_delete sql-backup --'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object '
  [[ $output == --target ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --t'
  [[ $output == --target ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-bucket --t'
  [[ $output == --target ]]
  run -0 complete_line 'google_cloud_platform_delete project '
  [[ $output == --target ]]
  run -0 complete_line 'google_cloud_platform_delete default-network '
  [[ $output == --target ]]
  mkdir -p "$HOME/.config/gcp/directory.env"
  touch "$HOME/.config/gcp/"{foo-dev,foo-stg,other,'bad name'}.env
  GCP_TARGET=other run -0 complete_line 'google_cloud_platform_delete gcs-object --target foo-'
  diff -u <(printf '%s\n' foo-dev foo-stg) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --target '
  diff -u <(printf '%s\n' foo-dev foo-stg other) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete project --target foo-'
  diff -u <(printf '%s\n' foo-dev foo-stg) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete default-network --target foo-'
  diff -u <(printf '%s\n' foo-dev foo-stg) <(echo "$output")
  run -0 complete_line 'google_cloud_platform_delete gcs-object --other '
  [[ -z $output ]]
}

@test "Tab offers --execute for project and default-network only after an allowed target and an option prefix" {
  for task in project default-network; do
    for target in dev stg staging; do
      run -0 complete_line "google_cloud_platform_delete $task --target $target --e"
      [[ $output == --execute ]]
    done
    for args in 'dev ' 'dev g' 'prod --e' 'foo-dev --e' 'dev --execute --e'; do
      run -0 complete_line "google_cloud_platform_delete $task --target $args"
      [[ -z $output ]]
    done
  done
}

@test "Tab completes the gs:// scheme without a space and leaves resource names alone" {
  run -0 complete_line 'google_cloud_platform_delete gcs-object --target dev g'
  [[ $output == $'compopt -o nospace\ngs://' ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --target dev gs:/'
  [[ $output == $'compopt -o nospace\n//' ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --target dev gs://bucket/'
  [[ -z $output ]]
}

@test "Tab offers --execute only when starting an option after the Cloud Storage URI" {
  run -0 complete_line 'google_cloud_platform_delete gcs-object --e'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --target dev gs://bucket/path/ '
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --target dev gs://bucket/path/ --e'
  [[ $output == --execute ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object --target dev gs://bucket/day=1/a --e'
  [[ $output == --execute ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object --target dev gs://bucket/path/ --e'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-prefix --target dev gs://bucket/a --e'
  [[ -z $output ]]
  run -0 complete_line 'google_cloud_platform_delete gcs-object --target dev gs://bucket/a --execute --e'
  [[ -z $output ]]
}

@test "Tab offers --execute for a bucket only after a literal root and an explicit option prefix" {
  run -0 complete_line 'google_cloud_platform_delete gcs-bucket --target dev gs://bucket '
  [[ -z $output ]]
  for uri in gs://my-bucket gs://my-bucket/; do
    run -0 complete_line "google_cloud_platform_delete gcs-bucket --target dev $uri --e"
    [[ $output == --execute ]]
  done
  for uri in gs:// gs://bucket/path/ gs://bucket// 'gs://bucket*'; do
    run -0 complete_line "google_cloud_platform_delete gcs-bucket --target dev $uri --e"
    [[ -z $output ]]
  done
}
