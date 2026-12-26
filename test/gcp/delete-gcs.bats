#!/usr/bin/env bats

# Run in the CLI image. Only the Python lookup uses gcloud, with scratch credentials.
bats_require_minimum_version 1.5.0

setup_file() {
  export python
  python=$(gcloud info --format='value(basic.python_location)')
}

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/config"
  export CLOUDSDK_CORE_PROJECT=demo-project
  unset CLOUDSDK_ACTIVE_CONFIG_NAME
  export CALLS="$BATS_TEST_TMPDIR/calls" RESPONSES="$BATS_TEST_TMPDIR/responses"
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF2'
#!/bin/bash
case "$*" in
  "info --format=value(basic.python_location)") echo "$python" ;;
  "config list "*) echo "$CONFIG" ;;
  "projects describe demo-project --account=user@example.com --format=value(projectNumber)") echo 123 ;;
  "auth print-access-token --account=user@example.com") echo stub-token ;;
  *) echo "Unexpected gcloud call: $*" >&2; exit 1 ;;
esac
EOF2
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH" CONFIG='{"core":{"account":"user@example.com"}}'
  echo '200 {"projectNumber":"123"}' >"$RESPONSES"
  client=("$python" -I "$BATS_TEST_DIRNAME/storage-stub.py")
  object=(object dev 'gs://my-bucket/tmp/a b')
  prefix=(prefix dev gs://my-bucket/tmp/)
}

# script gives the client a real terminal. Only the stub sees its requests.
execute() {
  local command
  printf -v command '%q ' "${client[@]}" "$@" --execute
  timeout 5s script -qec "$command" /dev/null
}

@test "deletion rejects a missing or invalid project ID and a configuration override" {
  for project in '' 'invalid_project'; do
    CLOUDSDK_CORE_PROJECT=$project run -1 bash delete/gcs.sh "${object[@]}"
    [[ $output == *'valid project ID'* ]]
  done
  CLOUDSDK_ACTIVE_CONFIG_NAME=prod run -1 "${client[@]}" "${object[@]}"
  [[ $output == *override* ]]
  [[ ! -e $CALLS ]]
}

@test "deletion rejects bucket roots, ambiguous paths, globs, versions and mismatched modes" {
  for path in '' / //tmp/ /tmp /tmp// /./ /tmp/../ '/*/' '/tmp?/'; do
    run -1 "${client[@]}" prefix dev "gs://my-bucket$path"
  done
  for path in '' / /tmp/ '/tmp/*' '/tmp/a#12' '/tmp/[x]' $'/a\nb'; do
    run -1 "${client[@]}" object dev "gs://my-bucket$path"
  done
  [[ ! -e $CALLS ]]
}

@test "deletion refuses a missing sign-in, impersonation and a bucket owned by another project" {
  CONFIG=null run -1 "${client[@]}" "${object[@]}"
  CONFIG='{"core":{"account":"user@example.com"},"auth":{"impersonate_service_account":"other"}}' run -1 "${client[@]}" "${object[@]}"
  [[ ! -e $CALLS ]]
  echo '200 {"projectNumber":"124"}' >"$RESPONSES"
  run -1 "${client[@]}" "${object[@]}"
  [[ $output == *'does not belong to project demo-project'* ]]
  [[ $(<"$CALLS") == 'GET /storage/v1/b/my-bucket?fields=projectNumber' ]]
}

@test "single object preview reports the exact generation and account without a write or token" {
  echo '200 {"name":"tmp/a b","generation":"91"}' >>"$RESPONSES"
  run -0 "${client[@]}" "${object[@]}"
  [[ $output == *"gs://my-bucket/tmp/a b"*'generation 91'*'Dry run'* ]]
  grep -Fx 'Target: dev   Project: demo-project   Account: user@example.com' <<<"$output"
  [[ $output != *stub-token* ]]
  diff -u - "$CALLS" <<'EOF2'
GET /storage/v1/b/my-bucket?fields=projectNumber
GET /storage/v1/b/my-bucket/o/tmp%2Fa%20b?fields=name%2Cgeneration
EOF2
}

@test "any target can preview, but only dev, stg and staging can execute" {
  for target in prod foo-dev unknown; do
    run -1 execute prefix "$target" gs://my-bucket/tmp/ </dev/null
    [[ $output == *'requires a target named dev, stg or staging'* ]]
  done
  [[ ! -e $CALLS ]]
  echo '200 {}' >>"$RESPONSES"
  run -0 "${client[@]}" prefix prod gs://my-bucket/tmp/
  [[ $output == *'Target: prod'*'Nothing deleted.'* ]]
  for target in dev stg staging; do
    run -0 execute prefix "$target" gs://my-bucket/tmp/ </dev/null
    [[ $output == *'Nothing deleted.'* ]]
  done
  run ! grep '^DELETE' "$CALLS"
}

@test "execution requires a terminal, the project ID and the exact URI" {
  echo '200 {"name":"tmp/a b","generation":"91"}' >>"$RESPONSES"
  run -1 "${client[@]}" "${object[@]}" --execute <<<$'demo-project\ngs://my-bucket/tmp/a b'
  [[ $output == *terminal* && ! -e $CALLS ]]
  for answer in $'other-project\ngs://my-bucket/tmp/a b' $'demo-project\ngs://my-bucket/tmp/a'; do
    run -1 execute "${object[@]}" <<<"$answer"
    [[ $output == *'Confirmation did not match'* ]]
  done
  run ! grep '^DELETE' "$CALLS"
}

@test "a confirmed object delete matches the live generation and never specifies a version" {
  printf '%s\n' '200 {"name":"tmp/a b","generation":"91"}' 204 >>"$RESPONSES"
  run -0 execute "${object[@]}" <<<$'demo-project\ngs://my-bucket/tmp/a b'
  [[ $(grep '^DELETE' "$CALLS") == 'DELETE /storage/v1/b/my-bucket/o/tmp%2Fa%20b?ifGenerationMatch=91' ]]
}

@test "a prefix preview follows even an empty page and lists nested objects without deleting" {
  cat >>"$RESPONSES" <<'EOF2'
200 {"nextPageToken":"a+b"}
200 {"items":[{"name":"tmp/a","generation":"10"},{"name":"tmp/sub/b","generation":"11"}]}
EOF2
  run -0 "${client[@]}" "${prefix[@]}"
  [[ $output == *'tmp/a'*'tmp/sub/b'*'Live objects: 2'*'Dry run'* ]]
  diff -u - "$CALLS" <<'EOF2'
GET /storage/v1/b/my-bucket?fields=projectNumber
GET /storage/v1/b/my-bucket/o?prefix=tmp%2F&fields=nextPageToken%2Citems%28name%2Cgeneration%29
GET /storage/v1/b/my-bucket/o?prefix=tmp%2F&fields=nextPageToken%2Citems%28name%2Cgeneration%29&pageToken=a%2Bb
EOF2
}

@test "an empty prefix result, failed page or unexpected object never triggers a partial plan" {
  echo '200 {}' >>"$RESPONSES"
  run -0 execute "${prefix[@]}" </dev/null
  [[ $output == *'Live objects: 0'*'Nothing deleted'* ]]
  for page in '403' '200 {"items":[{"name":"tmp-other/a","generation":"11"}]}' '200 {"items":[{"name":"tmp/b","generation":"0"}]}'; do
    printf '%s\n' '200 {"projectNumber":"123"}' '200 {"items":[{"name":"tmp/a","generation":"10"}],"nextPageToken":"more"}' "$page" >"$RESPONSES"
    run -1 execute "${prefix[@]}" <<<$'demo-project\ngs://my-bucket/tmp/'
  done
  run ! grep '^DELETE' "$CALLS"
}

@test "a confirmed prefix uses only listed generations and stops on the first replacement" {
  cat >>"$RESPONSES" <<'EOF2'
200 {"items":[{"name":"tmp/a*#","generation":"10"}],"nextPageToken":"more"}
200 {"items":[{"name":"tmp/sub/b","generation":"11"},{"name":"tmp/c","generation":"12"}]}
204
412
EOF2
  run -1 execute "${prefix[@]}" <<<$'demo-project\ngs://my-bucket/tmp/'
  [[ $output == *'Live objects: 3'*"Deleted 'tmp/a*#'"*'HTTP 412'* ]]
  diff -u - <(tail -n +4 "$CALLS") <<'EOF2'
DELETE /storage/v1/b/my-bucket/o/tmp%2Fa%2A%23?ifGenerationMatch=10
DELETE /storage/v1/b/my-bucket/o/tmp%2Fsub%2Fb?ifGenerationMatch=11
EOF2
}
