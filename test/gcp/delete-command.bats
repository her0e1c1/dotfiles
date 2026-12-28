#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  repo="$BATS_TEST_DIRNAME/../.."
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  export GCP_TARGET=dev PATH="$repo/home/.local/bin:$PATH"
  unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  gcp="$HOME/dotfiles/gcp"
  target_tasks=(project default-network artifacts pubsub secretmanager cloudrun)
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

@test "only the separate delete command lists deletion tasks" {
  unset GCP_TARGET
  run -0 google_cloud_platform_delete
  grep -F gcs-object <<<"$output"
  grep -F gcs-prefix <<<"$output"
  grep -F gcs-bucket <<<"$output"
  for task in "${target_tasks[@]}"; do
    grep -E "^${task}[[:space:]]" <<<"$output"
    grep -F "$task [--execute]" <<<"$output"
  done
  grep -F 'gcp use' <<<"$output"
  grep -F 'DELETE_ENABLED=ON' <<<"$output"
  run ! grep -F -- --target <<<"$output"
  run ! grep -F sql-backup <<<"$output"
  run -0 gcp
  run ! grep -E '^(gcs-object|gcs-prefix|gcs-bucket|project|default-network|artifacts|pubsub|secretmanager|cloudrun)[[:space:]]' <<<"$output"
  run ! gcp gcs-object gs://bucket/key
  for task in "${target_tasks[@]}"; do
    run ! gcp "$task"
  done
  run -2 gcp -C "$gcp/delete" gcs-object gs://bucket/key
  run -0 google_cloud_platform_delete gcs-prefix --help
  for task in "${target_tasks[@]}"; do
    run -0 google_cloud_platform_delete "$task" --help
    grep -F "$task [--execute]" <<<"$output"
  done
  test ! -e "$HOME/call"
}

@test "deletion refuses ordinary tasks, patterns and chained tasks" {
  for name in sql-backup 'gcs-*' --all; do
    run -2 google_cloud_platform_delete "$name"
  done
  run -2 google_cloud_platform_delete gcs-object gs://bucket/key ::: gcs-prefix gs://bucket/path/
  test ! -e "$HOME/call"
}

@test "GCS tasks preview exactly one URI using the selected target and propagate failures" {
  export usage_execute=true usage_target=other
  for mode in object prefix bucket; do
    case $mode in
    object) uri='gs://bucket/some files' ;;
    prefix) uri='gs://bucket/some files/' ;;
    bucket) uri='gs://bucket' ;;
    *) return 1 ;;
    esac
    STUB_STATUS=7 run -7 google_cloud_platform_delete "gcs-$mode" "$uri"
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

@test "target-only tasks preview the selected target without a URI and propagate failures" {
  export usage_execute=true usage_target=other
  for task in "${target_tasks[@]}"; do
    GCP_TARGET=stg STUB_STATUS=7 run -7 google_cloud_platform_delete "$task"
    expect_task_call "$task" stg
  done
}

@test "deletion stops before Docker and points to gcp use without a selected target" {
  unset GCP_TARGET
  run -2 google_cloud_platform_delete gcs-object gs://bucket/key
  grep -F 'gcp use' <<<"$output"
  for task in "${target_tasks[@]}"; do
    GCP_TARGET='' run -2 google_cloud_platform_delete "$task"
    grep -F 'gcp use' <<<"$output"
  done
  test ! -e "$HOME/call"
}

@test "deletion refuses target, project and configuration overrides" {
  run ! google_cloud_platform_delete gcs-object --target other gs://bucket/key
  CLOUDSDK_CORE_PROJECT=other run ! google_cloud_platform_delete gcs-object gs://bucket/key
  CLOUDSDK_ACTIVE_CONFIG_NAME=other run ! google_cloud_platform_delete gcs-object gs://bucket/key
  for task in "${target_tasks[@]}"; do
    run ! google_cloud_platform_delete "$task" --target other
    CLOUDSDK_CORE_PROJECT=other run ! google_cloud_platform_delete "$task"
    CLOUDSDK_ACTIVE_CONFIG_NAME=other run ! google_cloud_platform_delete "$task"
  done
  test ! -e "$HOME/call"
}

@test "deletion rejects extra arguments, including --execute=false" {
  for arg in --execute=false --yes --force gs://bucket/other other-project; do
    run ! google_cloud_platform_delete gcs-object gs://bucket/key "$arg"
    grep -F 'Usage:' <<<"$output"
    for task in "${target_tasks[@]}"; do
      run ! google_cloud_platform_delete "$task" "$arg"
      grep -F 'Usage:' <<<"$output"
    done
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
  commands=('google_cloud_platform_delete gcs-prefix gs://bucket/path/ --execute'
    'google_cloud_platform_delete gcs-bucket gs://bucket/ --execute')
  for task in "${target_tasks[@]}"; do
    commands+=("google_cloud_platform_delete $task --execute")
  done
  for cmd in "${commands[@]}"; do
    run ! in_terminal "echo yes | $cmd"
    grep -F 'requires a terminal' <<<"$output"
    run ! in_terminal "$cmd >/dev/null"
    grep -F 'requires a terminal' <<<"$output"
  done
  test ! -e "$HOME/call"
}

@test "an explicit --execute reaches the confirmation script in a terminal" {
  run -0 in_terminal 'google_cloud_platform_delete gcs-prefix gs://bucket/path/ --execute'
  grep -Fx -- --execute "$HOME/call"
  run -0 in_terminal 'google_cloud_platform_delete gcs-bucket gs://bucket/ --execute'
  grep -Fx -- --execute "$HOME/call"
  for task in "${target_tasks[@]}"; do
    GCP_TARGET=foo-dev run -0 in_terminal "google_cloud_platform_delete $task --execute"
    expect_task_call "$task" foo-dev --execute
  done
}
