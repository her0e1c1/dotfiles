#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

load ../gcp/cli

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/bin" "$HOME/dotfiles/gcp"
  copy_cli "$HOME/dotfiles/gcp"
  printf '#!/bin/sh\ntouch "%s/mise-called"\nexit 1\n' "$HOME" >"$HOME/bin/mise"
  chmod +x "$HOME/bin/mise"
  PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../home/.local/bin:$PATH"
  cd -- "$BATS_TEST_TMPDIR" || return
}

complete_line() {
  # shellcheck disable=SC2016
  bash -c 'alias google_cloud_platform=gcp
    source "$0" 2>/dev/null
    COMP_LINE=$3$1 COMP_POINT=${#COMP_LINE} COMP_KEY=$2 COMP_TYPE=9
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
    "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" "$1" "${2:-9}" "${3:-}"
}

@test "Tab after gcp offers command groups without mise or deletion commands" {
  run -0 complete_line 'gcp '
  grep -Fxq sql <<<"$output"
  grep -Fxq gke <<<"$output"
  grep -Fxq pubsub <<<"$output"
  grep -Fxq trigger <<<"$output"
  run ! grep -Exq 'sql-mysql-client|build-trigger|test-gcp|sync|gcs-object|gcs-prefix|gcs-bucket|project|default-network|artifacts|secretmanager|cloudrun' <<<"$output"
  run -0 complete_line 'gcp pubsub '
  [[ $output == listen ]]
  [[ ! -e $HOME/mise-called ]]
}

@test "Tab completes subcommands of gcp and its alias" {
  run -0 complete_line 'gcp sql b'
  [[ $output == backup ]]
  run -0 complete_line 'google_cloud_platform sql m'
  [[ $output == mysql-client ]]
  run -0 complete_line 'gcp gke p'
  [[ $output == port-forward ]]
  run -0 complete_line 'gcp auth '
  [[ $output == reset ]]
}

@test "Tab completes only the current command after a pipeline or conditional" {
  run -0 complete_line 'gcp sql b' 9 'true && '
  [[ $output == backup ]]
  run -0 complete_line 'gcp gke p' 9 'echo hi | '
  [[ $output == port-forward ]]
}

@test "Tab after a command and -- offers that command's options" {
  run -0 complete_line 'gcp sql backup --'
  diff -u <(printf '%s\n' --description --help --location) <(echo "$output")
  run -0 complete_line 'gcp gke network --d'
  [[ $output == --dry-run ]]
  run -0 complete_line 'google_cloud_platform login --a'
  [[ $output == $'--adc\n--adc-only' ]]
  run -0 complete_line 'gcp audit --'
  diff -u <(printf '%s\n' --help --since) <(echo "$output")
  [[ ! -e $HOME/mise-called ]]
}

@test "Tab includes short flags and ignores examples of other commands in the help" {
  run -0 complete_line 'gcp sql mysql-client -8'
  [[ $output == -8 ]]
  run -0 complete_line 'gcp gke port-forward -n'
  [[ $output == -n ]]
  run -0 complete_line 'gcp target rm --'
  [[ $output == --help ]]
}

stub_triggers() {
  export GCP_TARGET=dev
  mkdir -p "$HOME/.config/gcp"
  printf '%s\n' GOOGLE_CLOUD_PROJECT=demo-project LOCATION=us-west1 >"$HOME/.config/gcp/dev.env"
  cat >"$HOME/dotfiles/gcp/run.sh" <<'SH'
#!/bin/bash
[[ $PWD == "$HOME/dotfiles/gcp" && $* == "gcloud builds triggers list "* ]] || exit 1
echo "$GCP_TARGET" >>"$HOME/calls"
[[ -z ${FAIL_LOOKUP:-} ]] || exit 1
echo '[{"name":"disabled","disabled":true},{"name":"deploy-api"},{"name":"deploy-web"},{"name":"release"}]'
SH
  chmod +x "$HOME/dotfiles/gcp/run.sh"
}

@test "Tab offers trigger commands and run flags without listing triggers" {
  stub_triggers
  run -0 complete_line 'gcp trigger '
  diff -u <(printf '%s\n' list run show) <(sort <<<"$output")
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
  [[ $(<"$HOME/calls") == $'dev\ndev\ndev' ]]
}

@test "Shift-Tab filters matching trigger names with fzf" {
  stub_triggers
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
  diff -u <(printf '%s\n' add copy edit list rm) <(sort <<<"$output")
  run -0 complete_line 'gcp target list --'
  diff -u <(printf '%s\n' --all --help) <(echo "$output")
  run -0 complete_line 'gcp target add x --'
  diff -u <(printf '%s\n' --help --project) <(echo "$output")
}

@test "Tab offers existing targets for use, copy, edit, rm and billing export" {
  mkdir -p "$HOME/.config/gcp"
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env" "$HOME/.config/gcp/foo prod.env"
  for command in use 'target copy' 'target edit' 'target rm' 'setup billing --export-target'; do
    run -0 complete_line "gcp $command "
    diff -u <(printf '%s\n' foo-dev foo-prod) <(echo "$output")
    run -0 complete_line "gcp $command foo-p"
    [[ $output == foo-prod ]]
  done
  run -0 complete_line 'gcp setup billing --export-target=foo-p'
  [[ $output == foo-prod ]]
}

@test "Tab leaves the new name in gcp target copy empty" {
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

@test "the snippet picker completes trigger names and offers run options after --" {
  stub_triggers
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
  [[ $(<"$HOME/calls") == 'dev' ]]
  grep -Fx deploy-api rows
  grep -Fx 'gcp trigger run deploy-web' args
  run ! grep -Fx -- '--substitutions' records
  run -130 bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" <<'SH'
source "$1" 2>/dev/null
eval "$(my init bash)"
READLINE_LINE='gcp trigger run deploy-web --'
READLINE_POINT=${#READLINE_LINE}
my_readline snippet
SH
  grep -Fx -- '--substitutions' records
  [[ $(<"$HOME/calls") == 'dev' ]]
  run ! grep -F local-file rows
}

@test "Tab offers only the help flag at the root and omits installation options" {
  run -0 complete_line 'gcp --'
  [[ $output == --help ]]
  run -0 complete_line 'google_cloud_platform --'
  [[ $output == --help ]]
}
