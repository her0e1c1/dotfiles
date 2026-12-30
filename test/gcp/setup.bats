#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_TMPDIR" || return
  source_dir="$BATS_TEST_DIRNAME/../../gcp"
  cp "$source_dir/mise.toml" "$source_dir/target.sh" "$source_dir/target-value.sh" .
  mkdir scripts
  cp -R "$source_dir/scripts/billing" "$source_dir/scripts/setup.sh" scripts/
  export HOME="$PWD/home" GCP_TARGET=dev MISE_TRUSTED_CONFIG_PATHS="$PWD"
  export PATH="$PWD:$PATH" CALLS="$PWD/calls"
  mkdir -p "$HOME/.config/gcp"
  file=$(./target.sh dev)
  admin=$(./target.sh admin)
  echo GOOGLE_CLOUD_PROJECT=sample-project >"$file"
  table=gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
  console=https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export
  cat >run.sh <<'SH'
#!/bin/bash
source ./target-value.sh
file=$(./target.sh "$GCP_TARGET")
CLOUDSDK_CORE_PROJECT=${CLOUDSDK_CORE_PROJECT:-$(target_value "$file" GOOGLE_CLOUD_PROJECT)}
DEFAULT_LOCATION=$(target_value "$file" DEFAULT_LOCATION)
export CLOUDSDK_CORE_PROJECT DEFAULT_LOCATION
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
  run -2 mise run setup resources --export-target admin
  run ! mise run setup resources --create
  run ! mise run setup resources EU
  test ! -e "$CALLS"
}

@test "setup resources passes on the exit code when API enablement fails" {
  GCLOUD_EXIT=3 run -3 mise run setup resources
}

@test "setup billing prepares the dataset and saves the expected table before the export exists" {
  echo DEFAULT_LOCATION=asia-northeast1 >>"$file"
  export CLOUDSDK_CORE_PROJECT=other-project DEFAULT_LOCATION=US
  run -0 --separate-stderr mise run setup billing
  grep -Fx "$console" <<<"$stderr"
  grep -F 'Detailed usage cost for sample-project.billing' <<<"$stderr"
  grep -F 'run gcp billing' <<<"$output"
  [[ $stderr != *'gcp setup billing'* ]]
  diff -u - "$CALLS" <<EOF
billing projects describe sample-project --format=value(billingAccountName)
--location=asia-northeast1 mk --dataset --force sample-project:billing
EOF
  grep -Fx "BILLING_TABLE=sample-project.billing.$table" "$file"
  run -0 mise run setup billing
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
DEFAULT_LOCATION=asia-northeast1
BILLING_TABLE=sample-project.billing.$table
EOF
}

@test "setup billing supports a central dataset and preserves unrelated settings" {
  printf 'DEFAULT_LOCATION=EU\nBILLING_TABLE=old\nMYSQL_PWD=a=b' >>"$file"
  run -0 mise run setup billing --dataset admin-project.costs
  grep -Fx "$console" <<<"$output"
  grep -F 'Detailed usage cost for admin-project.costs' <<<"$output"
  diff -u - "$CALLS" <<EOF
billing projects describe sample-project --format=value(billingAccountName)
--location=EU mk --dataset --force admin-project:costs
EOF
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
DEFAULT_LOCATION=EU
MYSQL_PWD=a=b
BILLING_TABLE=admin-project.costs.$table
EOF
}

@test "setup billing uses the export target's project and location but saves the table on the selected target" {
  printf 'GOOGLE_CLOUD_PROJECT=admin-project\nDEFAULT_LOCATION=EU\nBILLING_TABLE=other\n' >"$admin"
  cp "$admin" original
  export CLOUDSDK_CORE_PROJECT=other-project GOOGLE_CLOUD_PROJECT=other-project DEFAULT_LOCATION=US
  run -0 mise run setup billing --export-target admin
  grep -Fx "$console" <<<"$output"
  grep -F 'Detailed usage cost for admin-project.billing' <<<"$output"
  diff -u - "$CALLS" <<EOF
billing projects describe sample-project --format=value(billingAccountName)
--location=EU mk --dataset --force admin-project:billing
EOF
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
BILLING_TABLE=admin-project.billing.$table
EOF
  diff original "$admin"
}

@test "setup billing accepts only a bare dataset name with an export target" {
  echo DEFAULT_LOCATION=US >>"$file"
  printf 'GOOGLE_CLOUD_PROJECT=admin-project\nDEFAULT_LOCATION=EU\n' >"$admin"
  run -2 mise run setup billing --export-target admin --dataset other-project.costs
  test ! -e "$CALLS"
  run -0 mise run setup billing --export-target admin --dataset costs
  grep -Fx -- '--location=EU mk --dataset --force admin-project:costs' "$CALLS"
  grep -Fx "BILLING_TABLE=admin-project.costs.$table" "$file"
}

@test "setup billing rejects invalid or incomplete export targets before cloud calls" {
  printf 'DEFAULT_LOCATION=US\nBILLING_TABLE=old\n' >>"$file"
  cp "$file" original
  run -2 mise run setup billing --export-target ''
  run -2 mise run setup billing --export-target ../admin
  run -2 mise run setup billing --export-target admin
  grep -F 'gcp target add admin' <<<"$output"
  echo DEFAULT_LOCATION=EU >"$admin"
  run -2 mise run setup billing --export-target admin
  grep -F GOOGLE_CLOUD_PROJECT <<<"$output"
  echo GOOGLE_CLOUD_PROJECT=admin-project >"$admin"
  run -2 mise run setup billing --export-target admin
  grep -F DEFAULT_LOCATION <<<"$output"
  grep -F admin <<<"$output"
  test ! -e "$CALLS"
  diff original "$file"
}

@test "setup billing preserves the target and reports the console URL and dataset error on failure" {
  printf 'DEFAULT_LOCATION=EU\nBILLING_TABLE=old\n' >>"$file"
  cp "$file" original
  ACCOUNT=billingAccounts/111111-222222-333333 BQ_EXIT=3 run -3 --separate-stderr mise run setup billing
  grep -Fx 'https://console.cloud.google.com/billing/111111-222222-333333/export' <<<"$stderr"
  grep -Fx 'bq output' <<<"$stderr"
  diff original "$file"
}

@test "setup stops before BigQuery without a selected target, valid dataset or account" {
  echo DEFAULT_LOCATION=EU >>"$file"
  GCP_TARGET='' run -2 mise run setup billing
  run -2 mise run setup billing --dataset ''
  run -2 mise run setup billing --dataset invalid.name.extra
  test ! -e "$CALLS"
  ACCOUNT='' run -1 mise run setup billing
  [[ $output != *console.cloud.google.com* ]]
  test "$(wc -l <"$CALLS")" -eq 1
  run ! grep BILLING_TABLE "$file"
}

@test "setup billing stops before cloud calls and explains how to set a missing or empty target location" {
  DEFAULT_LOCATION=US run -2 --separate-stderr mise run setup billing
  grep -F DEFAULT_LOCATION <<<"$stderr"
  grep -F 'gcp target edit' <<<"$stderr"
  grep -F '.config/gcp/dev.env' <<<"$stderr"
  echo DEFAULT_LOCATION= >>"$file"
  run -2 mise run setup billing
  test ! -e "$CALLS"
  run ! grep BILLING_TABLE "$file"
}

@test "setup billing rejects creation flags and command-line locations before cloud calls" {
  echo DEFAULT_LOCATION=asia-northeast1 >>"$file"
  run ! mise run setup billing EU
  run ! mise run setup billing --create
  run ! mise run setup billing --create-location
  run ! mise run setup billing --create-location EU
  test ! -e "$CALLS"
}
