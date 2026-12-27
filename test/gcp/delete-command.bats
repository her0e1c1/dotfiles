#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  repo="$BATS_TEST_DIRNAME/../.."
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  export GCP_TARGET=other PATH="$repo/home/.local/bin:$PATH"
  unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  gcp="$HOME/dotfiles/gcp"
  mkdir -p "$gcp/delete" "$BATS_TEST_TMPDIR/elsewhere"
  cp "$repo/gcp/mise.toml" "$gcp/"
  cp "$repo/gcp/delete/mise.toml" "$gcp/delete/"
  cat >"$gcp/run.sh" <<'SH'
#!/bin/sh
pwd -P >"$HOME/call"
printf '%s\n' "$GCP_TARGET" "$@" >>"$HOME/call"
exit "${STUB_STATUS:-0}"
SH
  chmod +x "$gcp/run.sh"
  cd "$BATS_TEST_TMPDIR/elsewhere" || return
}

@test "only the separate delete command lists GCS, project and default network deletion tasks" {
  run -0 google_cloud_platform_delete
  grep -F gcs-object <<<"$output"
  grep -F gcs-prefix <<<"$output"
  grep -F gcs-bucket <<<"$output"
  grep -E '^project[[:space:]]' <<<"$output"
  grep -E '^default-network[[:space:]]' <<<"$output"
  run ! grep -F sql-backup <<<"$output"
  run -0 gcp
  run ! grep -E '^(gcs-object|gcs-prefix|gcs-bucket|project|default-network)[[:space:]]' <<<"$output"
  run ! gcp gcs-object --target dev gs://bucket/key
  run ! gcp project --target dev
  run ! gcp default-network --target dev
  run -2 gcp -C "$gcp/delete" gcs-object --target dev gs://bucket/key
  run -0 google_cloud_platform_delete gcs-prefix --help
  run -0 google_cloud_platform_delete project --help
  grep -F 'project --target NAME' <<<"$output"
  run -0 google_cloud_platform_delete default-network --help
  grep -F 'default-network --target NAME [--execute]' <<<"$output"
  grep -F 'DELETE_ENABLED=ON' <<<"$output"
  test ! -e "$HOME/call"
}

@test "deletion refuses ordinary tasks, patterns and chained tasks" {
  for name in sql-backup 'gcs-*' --all; do
    run -2 google_cloud_platform_delete "$name"
  done
  run -2 google_cloud_platform_delete gcs-object --target dev gs://bucket/key ::: gcs-prefix --target dev gs://bucket/path/
  test ! -e "$HOME/call"
}

@test "GCS tasks preview exactly one URI using the named target and propagate failures" {
  export usage_execute=true usage_target=other
  for mode in object prefix bucket; do
    case $mode in
    object) uri='gs://bucket/some files' ;;
    prefix) uri='gs://bucket/some files/' ;;
    bucket) uri='gs://bucket' ;;
    *) return 1 ;;
    esac
    STUB_STATUS=7 run -7 google_cloud_platform_delete "gcs-$mode" --target dev "$uri"
    diff -u - "$HOME/call" <<EOF
$(cd "$gcp" && pwd -P)
dev
bash
delete/gcs.sh
$mode
$uri
EOF
  done
}

expect_task_call() {
  printf '%s\n' "$(cd "$gcp" && pwd -P)" "$2" bash "delete/$1.sh" "${@:3}" | diff -u - "$HOME/call"
}

@test "project and default-network preview the explicit target without a URI and propagate failures" {
  export usage_execute=true usage_target=other
  for task in project default-network; do
    STUB_STATUS=7 run -7 google_cloud_platform_delete "$task" --target dev
    expect_task_call "$task" dev
  done
}

@test "deletion requires one explicit target and refuses project or configuration overrides" {
  run ! google_cloud_platform_delete gcs-object gs://bucket/key
  run ! google_cloud_platform_delete gcs-bucket gs://bucket
  run ! google_cloud_platform_delete gcs-object --target '' gs://bucket/key
  run ! google_cloud_platform_delete gcs-object --target dev --target other gs://bucket/key
  CLOUDSDK_CORE_PROJECT=other run ! google_cloud_platform_delete gcs-object --target dev gs://bucket/key
  CLOUDSDK_ACTIVE_CONFIG_NAME=other run ! google_cloud_platform_delete gcs-object --target dev gs://bucket/key
  for task in project default-network; do
    run ! google_cloud_platform_delete "$task"
    run ! google_cloud_platform_delete "$task" --target ''
    run ! google_cloud_platform_delete "$task" --target dev --target other
    CLOUDSDK_CORE_PROJECT=other run ! google_cloud_platform_delete "$task" --target dev
    CLOUDSDK_ACTIVE_CONFIG_NAME=other run ! google_cloud_platform_delete "$task" --target dev
  done
  test ! -e "$HOME/call"
}

@test "deletion rejects extra arguments, including --execute=false" {
  for arg in --execute=false --yes --force gs://bucket/other other-project; do
    run ! google_cloud_platform_delete gcs-object --target dev gs://bucket/key "$arg"
    grep -F 'Usage:' <<<"$output"
    run ! google_cloud_platform_delete project --target dev "$arg"
    grep -F 'Usage:' <<<"$output"
    run ! google_cloud_platform_delete default-network --target dev "$arg"
    grep -F 'Usage:' <<<"$output"
  done
  test ! -e "$HOME/call"
}

in_terminal() {
  if [[ $OSTYPE == darwin* ]]; then
    script -q /dev/null sh -c "$1"
  else
    script -qec "$1" /dev/null
  fi
}

@test "--execute refuses piped confirmation and hidden previews before starting Docker" {
  for cmd in 'google_cloud_platform_delete gcs-prefix --target dev gs://bucket/path/ --execute' \
    'google_cloud_platform_delete gcs-bucket --target dev gs://bucket/ --execute' \
    'google_cloud_platform_delete project --target dev --execute' \
    'google_cloud_platform_delete default-network --target dev --execute'; do
    run ! in_terminal "echo yes | $cmd"
    grep -F 'requires a terminal' <<<"$output"
    run ! in_terminal "$cmd >/dev/null"
    grep -F 'requires a terminal' <<<"$output"
  done
  test ! -e "$HOME/call"
}

@test "an explicit --execute reaches the confirmation script in a terminal" {
  run -0 in_terminal 'google_cloud_platform_delete gcs-prefix --target dev gs://bucket/path/ --execute'
  grep -Fx -- --execute "$HOME/call"
  run -0 in_terminal 'google_cloud_platform_delete gcs-bucket --target dev gs://bucket/ --execute'
  grep -Fx -- --execute "$HOME/call"
  for task in project default-network; do
    run -0 in_terminal "google_cloud_platform_delete $task --target stg --execute"
    expect_task_call "$task" stg --execute
  done
}
