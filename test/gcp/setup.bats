#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_TMPDIR" || return
  source_dir="$BATS_TEST_DIRNAME/../../gcp"
  cp "$source_dir/mise.toml" "$source_dir/target.sh" .
  mkdir scripts
  cp -R "$source_dir/scripts/billing" "$source_dir/scripts/setup.sh" scripts/
  export HOME="$PWD/home" GCP_TARGET=dev MISE_TRUSTED_CONFIG_PATHS="$PWD"
  export PATH="$PWD:$PATH" CALLS="$PWD/calls"
  mkdir -p "$HOME/.config/gcp"
  file=$(./target.sh dev)
  echo GOOGLE_CLOUD_PROJECT=sample-project >"$file"
  table=gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
  console=https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export
  cat >run.sh <<'SH'
#!/bin/bash
: "${CLOUDSDK_CORE_PROJECT:=sample-project}"
export CLOUDSDK_CORE_PROJECT
unset DEFAULT_LOCATION
if setting=$(grep '^DEFAULT_LOCATION=' "$(./target.sh "$GCP_TARGET")"); then
  export "$setting"
fi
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
  echo BILLING_TABLE=old >>"$file"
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
  run -2 mise run setup resources --create
  run ! mise run setup resources EU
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
GOOGLE_CLOUD_PROJECT=sample-project
BILLING_TABLE=sample-project.billing.$table
EOF
}

@test "setup billing supports a central dataset and preserves unrelated settings" {
  printf 'DEFAULT_LOCATION=EU\nBILLING_TABLE=old\nMYSQL_PWD=a=b' >>"$file"
  run -0 mise run setup billing --dataset admin-project.costs --create
  grep -Fx "$console" <<<"$output"
  grep -Fx -- '--location=EU mk --dataset admin-project:costs' "$CALLS"
  grep -F 'gcp setup billing --dataset admin-project.costs' <<<"$output"
  grep -Fx BILLING_TABLE=old "$file"
  run -0 mise run setup billing --dataset admin-project.costs
  grep -Fx "show admin-project:costs.$table" "$CALLS"
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
DEFAULT_LOCATION=EU
MYSQL_PWD=a=b
BILLING_TABLE=admin-project.costs.$table
EOF
}

@test "an unreadable export gives console instructions without changing the target" {
  cp "$file" original
  BQ_EXIT=1 run -1 mise run setup billing
  grep -Fx "$console" <<<"$output"
  grep -F 'gcp setup billing --dataset sample-project.billing --create.' <<<"$output"
  diff original "$file"
}

@test "setup billing prints the account's export URL even when dataset creation fails" {
  echo DEFAULT_LOCATION=EU >>"$file"
  ACCOUNT=billingAccounts/111111-222222-333333 BQ_EXIT=1 run -1 --separate-stderr mise run setup billing --create
  grep -Fx 'https://console.cloud.google.com/billing/111111-222222-333333/export' <<<"$stderr"
  run ! grep BILLING_TABLE "$file"
}

@test "setup stops before BigQuery without a selected target, valid dataset or account" {
  GCP_TARGET='' run -2 mise run setup billing
  run -2 mise run setup billing --dataset invalid.name.extra
  test ! -e "$CALLS"
  ACCOUNT='' run -1 mise run setup billing
  [[ $output != *console.cloud.google.com* ]]
  test "$(wc -l <"$CALLS")" -eq 1
  run ! grep BILLING_TABLE "$file"
}

@test "setup billing creates a dataset in the target location only with --create" {
  echo DEFAULT_LOCATION=asia-northeast1 >>"$file"
  run -0 mise run setup billing
  run ! grep 'mk --dataset' "$CALLS"
  DEFAULT_LOCATION=US run -0 mise run setup billing --create
  grep -Fx -- '--location=asia-northeast1 mk --dataset sample-project:billing' "$CALLS"
}

@test "creation stops before cloud calls and explains how to set a missing or empty target location" {
  DEFAULT_LOCATION=US run -2 --separate-stderr mise run setup billing --create
  grep -F DEFAULT_LOCATION <<<"$stderr"
  grep -F 'gcp target edit' <<<"$stderr"
  grep -F '.config/gcp/dev.env' <<<"$stderr"
  echo DEFAULT_LOCATION= >>"$file"
  run -2 mise run setup billing --create
  test ! -e "$CALLS"
}

@test "setup billing rejects command-line locations before cloud calls" {
  echo DEFAULT_LOCATION=asia-northeast1 >>"$file"
  run ! mise run setup billing EU
  run ! mise run setup billing --create EU
  run ! mise run setup billing --create-location
  run ! mise run setup billing --create-location EU
  test ! -e "$CALLS"
}
