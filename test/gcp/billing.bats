#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/gcloud-config"
  export PATH="$BATS_TEST_TMPDIR:$PATH" CALLS="$BATS_TEST_TMPDIR/calls"
  export CLOUDSDK_CORE_PROJECT=sample-project
  export BILLING_TABLE=billing-admin.billing.gcp_billing_export_resource_v1_0A1B2C_3D4E5F_6A7B8C
  touch "$CALLS"

  cat >"$BATS_TEST_TMPDIR/bq" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" >>"$CALLS"
if [[ ${BQ_EXIT:-0} != 0 ]]; then
  echo "BigQuery error" >&2
  exit "$BQ_EXIT"
fi
echo "| cost | currency | service | resource |"
EOF
  chmod +x "$BATS_TEST_TMPDIR/bq"
}

options() {
  sed '/^$/,$d' "$CALLS"
}

query() {
  sed '1,/^$/d' "$CALLS"
}

@test "billing runs one query in the target's project and prints its table" {
  run -0 --separate-stderr bash container/billing.sh costs --month=2026-11 --limit=5
  [[ $output == '| cost | currency | service | resource |' ]]
  [[ -z $stderr ]]
  diff -u - <(options) <<'EOF'
--project_id=sample-project
--format=pretty
query
--use_legacy_sql=false
--max_rows=5
--parameter=project::sample-project
--parameter=month::202611
--parameter=limit:INT64:5
EOF
}

@test "billing defaults to the current invoice month and 50 resources" {
  run -0 --separate-stderr bash container/billing.sh costs
  grep -Fx -- '--parameter=month::' "$CALLS"
  grep -Fx -- '--parameter=limit:INT64:50' "$CALLS"
  grep -Fx -- '--max_rows=50' "$CALLS"
}

@test "billing reads the export table and takes every other value as a parameter" {
  bash container/billing.sh costs --month=2026-11
  query | grep -F "FROM \`$BILLING_TABLE\`"
  query | grep -F 'project.id = @project'
  query | grep -F 'LIMIT @limit'
  run ! grep -F -e sample-project -e 2026 <(query)
}

@test "billing preserves the query error and exit code and suggests checking the export and access" {
  BQ_EXIT=3 run -3 --separate-stderr bash container/billing.sh costs
  [[ -z $output ]]
  grep -Fx 'BigQuery error' <<<"$stderr"
  grep -F 'Detailed usage cost to billing-admin.billing' <<<"$stderr"
  grep -F "read $BILLING_TABLE" <<<"$stderr"
}

@test "billing without a table says how to set it and runs no query" {
  BILLING_TABLE='' run -2 --separate-stderr bash container/billing.sh costs
  grep -F 'BILLING_TABLE is required. Run gcp setup billing' <<<"$stderr"
  CLOUDSDK_CORE_PROJECT='' run ! bash container/billing.sh costs
  [[ ! -s $CALLS ]]
}

@test "billing rejects a table, month or limit that is not valid, and runs no query" {
  for table in 'a.b.gcp_billing_export_v1_0A1B2C_3D4E5F_6A7B8C' \
    'a.b.gcp_billing_export_resource_v1_x` WHERE TRUE --' gcp_billing_export_resource_v1_x; do
    BILLING_TABLE=$table run -2 bash container/billing.sh costs
  done
  for option in --month=2026-13 --month=202611 --month=2026-1 --limit=0 --limit=-1 --limit=ten \
    --limit=1000000 --project=other --format=json; do
    run -2 bash container/billing.sh costs "$option"
  done
  [[ ! -s $CALLS ]]
}
