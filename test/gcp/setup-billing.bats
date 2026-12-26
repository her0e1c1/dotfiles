#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_TMPDIR" || return
  source_dir="$BATS_TEST_DIRNAME/../../gcp"
  cp "$source_dir/mise.toml" "$source_dir/target.sh" .
  mkdir scripts
  cp -R "$source_dir/scripts/billing" scripts/
  export HOME="$PWD/home" GCP_TARGET=dev MISE_TRUSTED_CONFIG_PATHS="$PWD"
  export PATH="$PWD:$PATH" CALLS="$PWD/calls"
  mkdir -p "$HOME/.config/gcp"
  file=$(./target.sh dev)
  echo GOOGLE_CLOUD_PROJECT=sample-project >"$file"
  table=gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
  cat >run.sh <<'SH'
#!/bin/bash
: "${CLOUDSDK_CORE_PROJECT:=sample-project}"
export CLOUDSDK_CORE_PROJECT
exec "$@"
SH
  cat >gcloud <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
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

@test "setup billing verifies the target's detailed export and saves it once" {
  export CLOUDSDK_CORE_PROJECT=other-project
  run -0 mise run setup billing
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
  printf 'BILLING_TABLE=old\nMYSQL_PWD=a=b' >>"$file"
  run -0 mise run setup billing --dataset admin-project.costs --create-location EU
  grep -Fx -- '--location=EU mk --dataset admin-project:costs' "$CALLS"
  grep -F 'gcp setup billing --dataset admin-project.costs' <<<"$output"
  grep -Fx BILLING_TABLE=old "$file"
  run -0 mise run setup billing --dataset admin-project.costs
  grep -Fx "show admin-project:costs.$table" "$CALLS"
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
MYSQL_PWD=a=b
BILLING_TABLE=admin-project.costs.$table
EOF
}

@test "an unreadable export gives console instructions without changing the target" {
  cp "$file" original
  BQ_EXIT=1 run -1 mise run setup billing
  grep -F 'https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export' <<<"$output"
  grep -F 'gcp setup billing --dataset sample-project.billing' <<<"$output"
  diff original "$file"
}

@test "setup stops before BigQuery without a selected target, valid dataset or account" {
  GCP_TARGET='' run -2 mise run setup billing
  run -2 mise run setup billing --dataset invalid.name.extra
  test ! -e "$CALLS"
  ACCOUNT='' run -1 mise run setup billing
  test "$(wc -l <"$CALLS")" -eq 1
  run ! grep BILLING_TABLE "$file"
}
