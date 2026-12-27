#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_TMPDIR" || return
  source_dir="$BATS_TEST_DIRNAME/../../gcp"
  cp "$source_dir/mise.toml" "$source_dir/target.sh" .
  ln -s "$source_dir/config.sh" .
  mkdir scripts
  cp -R "$source_dir/scripts/billing" "$source_dir/scripts/setup.sh" scripts/
  export HOME="$PWD/home" GCP_TARGET=dev MISE_TRUSTED_CONFIG_PATHS="$PWD"
  export PATH="$PWD:$PATH" CALLS="$PWD/calls"
  mkdir -p "$HOME/.config/gcp"
  file=$(./target.sh dev)
  echo 'project = "sample-project"' >"$file"
  table=gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
  console=https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export
  cat >run.sh <<'SH'
#!/bin/bash
: "${CLOUDSDK_CORE_PROJECT:=sample-project}"
export CLOUDSDK_CORE_PROJECT
DEFAULT_LOCATION=$(sed -n 's/^location = "\(.*\)"$/\1/p' "$(./target.sh "$GCP_TARGET")")
export DEFAULT_LOCATION
exec "$@"
SH
  cat >gcloud <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
if [[ $1 == services ]]; then
  exit "${GCLOUD_EXIT:-0}"
fi
echo "${ACCOUNT-billingAccounts/ABC123-456DEF-789ABC}"
SH
  cat >bq <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
echo "bq output"
exit "${BQ_EXIT:-0}"
SH
  chmod +x run.sh gcloud bq
}

@test "setup resources enables only the Cloud Asset API in the target project" {
  echo 'billing.table = "old"' >>"$file"
  cp "$file" original
  CLOUDSDK_CORE_PROJECT=other-project run -0 mise run setup resources
  diff -u - "$CALLS" <<'EOF'
services enable cloudasset.googleapis.com --project=sample-project
EOF
  diff original "$file"
}

@test "setup resources requires a target and rejects billing options before enabling the API" {
  GCP_TARGET='' CLOUDSDK_CORE_PROJECT=other-project run -2 mise run setup resources
  run -2 mise run setup resources --dataset costs
  run -2 mise run setup resources --dataset ''
  run -2 mise run setup resources --create-location
  run -2 mise run setup resources EU
  test ! -e "$CALLS"
}

@test "setup resources passes on the exit code when API enablement fails" {
  GCLOUD_EXIT=3 run -3 mise run setup resources
}

@test "setup billing verifies the target's detailed export and saves it once" {
  export CLOUDSDK_CORE_PROJECT=other-project
  run -0 --separate-stderr mise run setup billing
  grep -Fx "$console" <<<"$stderr"
  diff -u - "$CALLS" <<EOF
billing projects describe sample-project --format=value(billingAccountName)
show sample-project:billing.$table
EOF
  run -0 mise run setup billing
  diff -u - "$file" <<EOF
project = "sample-project"

[billing]
table = "sample-project.billing.$table"
EOF
}

@test "setup billing supports a central dataset and preserves unrelated settings" {
  printf '%s\n' 'billing.table = "old"' 'sql.password = "a=b"' 'cb.api.trigger = "deploy"' '# preserve this note' >>"$file"
  run -0 mise run setup billing --dataset admin-project.costs --create-location EU
  grep -Fx "$console" <<<"$output"
  grep -Fx -- '--location=EU mk --dataset admin-project:costs' "$CALLS"
  grep -F 'gcp setup billing --dataset admin-project.costs' <<<"$output"
  grep -Fx 'billing.table = "old"' "$file"
  run -0 mise run setup billing --dataset admin-project.costs
  grep -Fx "show admin-project:costs.$table" "$CALLS"
  grep -Fx "billing.table = \"admin-project.costs.$table\"" "$file"
  grep -Fx 'sql.password = "a=b"' "$file"
  grep -Fx '# preserve this note' "$file"
  test -n "$(find "$file" -perm 0600 -print)"
  run -0 ./config.sh presets
  [[ $output == api ]]
}

@test "an unreadable export gives console instructions without changing the target" {
  cp "$file" original
  BQ_EXIT=1 run -1 mise run setup billing
  grep -Fx "$console" <<<"$output"
  grep -F 'gcp setup billing --dataset sample-project.billing' <<<"$output"
  diff original "$file"
}

@test "setup billing prints the account's export URL even when dataset creation fails" {
  ACCOUNT=billingAccounts/111111-222222-333333 BQ_EXIT=1 run -1 --separate-stderr mise run setup billing --create-location EU
  grep -Fx 'https://console.cloud.google.com/billing/111111-222222-333333/export' <<<"$stderr"
  run ! grep billing "$file"
}

@test "setup stops before BigQuery without a selected target, valid dataset or account" {
  GCP_TARGET='' run -2 mise run setup billing
  run -2 mise run setup billing --dataset invalid.name.extra
  test ! -e "$CALLS"
  ACCOUNT='' run -1 mise run setup billing
  [[ $output != *console.cloud.google.com* ]]
  test "$(wc -l <"$CALLS")" -eq 1
  run ! grep billing "$file"
}

@test "only --create-location creates a dataset and its argument overrides the target location" {
  echo 'location = "asia-northeast1"' >>"$file"
  run -0 mise run setup billing
  run ! grep 'mk --dataset' "$CALLS"
  run -0 mise run setup billing --create-location
  grep -Fx -- '--location=asia-northeast1 mk --dataset sample-project:billing' "$CALLS"
  run -0 mise run setup billing --create-location EU
  grep -Fx -- '--location=EU mk --dataset sample-project:billing' "$CALLS"
}

@test "creation requires a location and a location alone cannot trigger creation" {
  run -2 mise run setup billing --create-location
  grep -F "Set location" <<<"$output"
  run -2 mise run setup billing EU
  test ! -e "$CALLS"
}
