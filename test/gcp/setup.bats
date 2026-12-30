#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$PWD/home" GCP_TARGET=dev
  export PATH="$PWD:$PATH" CALLS="$PWD/calls"
  mkdir -p "$HOME/.config/gcp"
  file="$HOME/.config/gcp/dev.env"
  admin="$HOME/.config/gcp/admin.env"
  echo GOOGLE_CLOUD_PROJECT=sample-project >"$file"
  table=gcp_billing_export_resource_v1_ABC123_456DEF_789ABC
  console=https://console.cloud.google.com/billing/ABC123-456DEF-789ABC/export
  cat >run.sh <<'SH'
#!/bin/bash
file="$HOME/.config/gcp/$GCP_TARGET.env"
CLOUDSDK_CORE_PROJECT=${CLOUDSDK_CORE_PROJECT:-$(sed -n 's/^GOOGLE_CLOUD_PROJECT=//p' "$file")}
LOCATION=$(sed -n 's/^LOCATION=//p' "$file")
export CLOUDSDK_CORE_PROJECT LOCATION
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
  CLOUDSDK_CORE_PROJECT=other-project run -0 ./cli.sh setup resources
  diff -u - "$CALLS" <<'EOF'
services enable cloudasset.googleapis.com --project=sample-project
EOF
  diff original "$file"
}

@test "setup resources requires a target and rejects billing options before enabling the API" {
  GCP_TARGET='' CLOUDSDK_CORE_PROJECT=other-project run -2 ./cli.sh setup resources
  run -2 ./cli.sh setup resources --dataset costs
  run -2 ./cli.sh setup resources --dataset ''
  run -2 ./cli.sh setup resources --export-target admin
  run ! ./cli.sh setup resources --create
  run ! ./cli.sh setup resources EU
  test ! -e "$CALLS"
}

@test "setup resources passes on the exit code when API enablement fails" {
  GCLOUD_EXIT=3 run -3 ./cli.sh setup resources
}

@test "setup billing creates a regional dataset for a zone and keeps the zone when saving the table" {
  echo LOCATION=asia-northeast1-a >>"$file"
  export CLOUDSDK_CORE_PROJECT=other-project LOCATION=US
  run -0 --separate-stderr ./cli.sh setup billing
  grep -Fx "$console" <<<"$stderr"
  grep -F 'Detailed usage cost for sample-project.billing' <<<"$stderr"
  grep -F 'run gcp billing' <<<"$output"
  [[ $stderr != *'gcp setup billing'* ]]
  diff -u - "$CALLS" <<EOF
billing projects describe sample-project --format=value(billingAccountName)
--location=asia-northeast1 mk --dataset --force sample-project:billing
EOF
  grep -Fx "BILLING_TABLE=sample-project.billing.$table" "$file"
  run -0 ./cli.sh setup billing
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
LOCATION=asia-northeast1-a
BILLING_TABLE=sample-project.billing.$table
EOF
}

@test "setup billing supports a central dataset and preserves unrelated settings" {
  printf 'LOCATION=EU\nBILLING_TABLE=old\nMYSQL_PWD=a=b' >>"$file"
  run -0 ./cli.sh setup billing --dataset admin-project.costs
  grep -Fx "$console" <<<"$output"
  grep -F 'Detailed usage cost for admin-project.costs' <<<"$output"
  diff -u - "$CALLS" <<EOF
billing projects describe sample-project --format=value(billingAccountName)
--location=EU mk --dataset --force admin-project:costs
EOF
  diff -u - "$file" <<EOF
GOOGLE_CLOUD_PROJECT=sample-project
LOCATION=EU
MYSQL_PWD=a=b
BILLING_TABLE=admin-project.costs.$table
EOF
}

@test "setup billing uses the export target's project and location but saves the table on the selected target" {
  printf 'GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=EU\nBILLING_TABLE=other\n' >"$admin"
  cp "$admin" original
  export CLOUDSDK_CORE_PROJECT=other-project GOOGLE_CLOUD_PROJECT=other-project LOCATION=US
  run -0 ./cli.sh setup billing --export-target admin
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
  echo LOCATION=US >>"$file"
  printf 'GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=us-west1-b\n' >"$admin"
  run -2 ./cli.sh setup billing --export-target admin --dataset other-project.costs
  test ! -e "$CALLS"
  run -2 ./cli.sh setup billing --export-target admin --dataset
  run -2 ./cli.sh setup billing --export-target --dataset costs
  test ! -e "$CALLS"
  run -0 ./cli.sh setup billing --export-target=admin --dataset=costs
  grep -Fx -- '--location=us-west1 mk --dataset --force admin-project:costs' "$CALLS"
  grep -Fx "BILLING_TABLE=admin-project.costs.$table" "$file"
}

@test "setup billing rejects invalid or incomplete export targets before cloud calls" {
  printf 'LOCATION=US\nBILLING_TABLE=old\n' >>"$file"
  cp "$file" original
  run -2 ./cli.sh setup billing --export-target ''
  run -2 ./cli.sh setup billing --export-target ../admin
  run -2 ./cli.sh setup billing --export-target admin
  grep -F 'gcp target add admin' <<<"$output"
  echo LOCATION=EU >"$admin"
  run -2 ./cli.sh setup billing --export-target admin
  grep -F GOOGLE_CLOUD_PROJECT <<<"$output"
  echo GOOGLE_CLOUD_PROJECT=admin-project >"$admin"
  run -2 ./cli.sh setup billing --export-target admin
  grep -F LOCATION <<<"$output"
  grep -F admin <<<"$output"
  test ! -e "$CALLS"
  diff original "$file"
}

@test "setup billing cannot replace a missing option value with a later occurrence" {
  echo LOCATION=EU >>"$file"
  cp "$file" original
  printf 'GOOGLE_CLOUD_PROJECT=admin-project\nLOCATION=EU\n' >"$admin"
  run -2 ./cli.sh setup billing --dataset --export-target --dataset costs
  run -2 ./cli.sh setup billing --dataset --help --dataset costs
  run -2 ./cli.sh setup billing --export-target= --export-target admin
  test ! -e "$CALLS"
  diff original "$file"
}

@test "setup billing preserves the target and reports the console URL and dataset error on failure" {
  printf 'LOCATION=EU\nBILLING_TABLE=old\n' >>"$file"
  cp "$file" original
  ACCOUNT=billingAccounts/111111-222222-333333 BQ_EXIT=3 run -3 --separate-stderr ./cli.sh setup billing
  grep -Fx 'https://console.cloud.google.com/billing/111111-222222-333333/export' <<<"$stderr"
  grep -Fx 'bq output' <<<"$stderr"
  diff original "$file"
}

@test "setup stops before BigQuery without a selected target, valid dataset or account" {
  echo LOCATION=EU >>"$file"
  GCP_TARGET='' run -2 ./cli.sh setup billing
  run -2 ./cli.sh setup billing --dataset ''
  run -2 ./cli.sh setup billing --dataset invalid.name.extra
  test ! -e "$CALLS"
  ACCOUNT='' run -1 ./cli.sh setup billing
  [[ $output != *console.cloud.google.com* ]]
  test "$(wc -l <"$CALLS")" -eq 1
  run ! grep BILLING_TABLE "$file"
}

@test "setup billing stops before cloud calls and explains how to set a missing or empty target location" {
  LOCATION=US run -2 --separate-stderr ./cli.sh setup billing
  grep -F LOCATION <<<"$stderr"
  grep -F 'gcp target edit' <<<"$stderr"
  grep -F '.config/gcp/dev.env' <<<"$stderr"
  echo LOCATION= >>"$file"
  run -2 ./cli.sh setup billing
  test ! -e "$CALLS"
  run ! grep BILLING_TABLE "$file"
}

@test "setup billing rejects creation flags and command-line locations before cloud calls" {
  echo LOCATION=asia-northeast1-a >>"$file"
  run ! ./cli.sh setup billing EU
  run ! ./cli.sh setup billing --create
  run ! ./cli.sh setup billing --create-location
  run ! ./cli.sh setup billing --create-location EU
  test ! -e "$CALLS"
}
