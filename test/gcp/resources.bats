#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export PATH="$BATS_TEST_TMPDIR:$PATH" CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/config"
  export CLOUDSDK_CORE_PROJECT=sample-project DEFAULT_LOCATION=us-central1
  export CALLS="$BATS_TEST_TMPDIR/calls" ASSETS="$BATS_TEST_TMPDIR/assets"
  echo '[]' >"$ASSETS"
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" >>"$CALLS"
cat "$ASSETS"
if [[ -n ${FAILURE:-} ]]; then
  echo "$FAILURE" >&2
  exit 3
fi
EOF
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
}

@test "resources searches common types across the project without a billing export or a result limit" {
  unset BILLING_TABLE
  run -0 --separate-stderr scripts/resources/inventory.py
  grep -Fx '0 services, 0 resources' <<<"$output"
  grep -F 'gcp resources --all' <<<"$output"
  diff -u - <(grep -v '^--asset-types=' "$CALLS") <<'EOF'
asset
search-all-resources
--scope=projects/sample-project
--read-mask=assetType,displayName,name,location,state
--format=json
--quiet
--page-size=500
EOF
  types=$(sed -n 's/^--asset-types=//p' "$CALLS" | tr ',' '\n')
  grep -Fx compute.googleapis.com/Instance <<<"$types"
  grep -Fx container.googleapis.com/Cluster <<<"$types"
  grep -Fx sqladmin.googleapis.com/Instance <<<"$types"
  grep -Fx run.googleapis.com/Service <<<"$types"
  run ! grep -E '/(Revision|Pod|Table|BackupRun)$' <<<"$types"
}

@test "resources groups by service, type and location, counting stopped instances and sampling sorted names" {
  cat >"$ASSETS" <<'EOF'
[
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"instances/worker-123","displayName":"worker","state":"TERMINATED"},
  {"assetType":"sqladmin.googleapis.com/Instance","location":"us-east1","name":"mysql"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"api-2"},
  {"assetType":"compute.googleapis.com/Disk","location":"us-east1-b","name":"//compute.googleapis.com/projects/p/zones/us-east1-b/disks/data"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-c","name":"api-3"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"api-1"},
  {"assetType":"compute.googleapis.com/Instance","location":"us-east1-b","name":"batch"}
]
EOF
  run -0 --separate-stderr scripts/resources/inventory.py
  diff -ub - <(echo "$output") <<'EOF'
Project  sample-project

RESOURCE  COUNT  LOCATION  NAMES
Compute Engine (compute)
  Disk      1  us-east1-b  data
  Instance  4  us-east1-b  api-1, api-2, batch, +1
  Instance  1  us-east1-c  api-3
Cloud SQL (sqladmin)
  Instance  1  us-east1    mysql

2 services, 7 resources
EOF
}

@test "resources --all searches without a type filter and reports unfamiliar services and missing locations" {
  cat >"$ASSETS" <<'EOF'
[
  {"assetType":"apps.k8s.io/Deployment","name":"web"},
  {"assetType":"run.googleapis.com/Revision","name":"v1","location":"us-east1"},
  {"assetType":"dns.googleapis.com/ManagedZone","name":"zones/public","location":"global"}
]
EOF
  run -0 --separate-stderr scripts/resources/inventory.py --all
  grep -Fx -- --page-size=500 "$CALLS"
  diff -ub - <(echo "$output") <<'EOF'
Project  sample-project

RESOURCE  COUNT  LOCATION  NAMES
apps.k8s.io
  Deployment  1  -         web
dns
  ManagedZone 1  global    public
Cloud Run (run)
  Revision    1  us-east1  v1

3 services, 3 resources
EOF
  run ! grep -F -- --asset-types "$CALLS"
}

@test "resources --service lists every matching resource with its location and state" {
  cat >"$ASSETS" <<'EOF'
[
  {"assetType":"compute.googleapis.com/Instance","name":"web","location":"us-east1-b","state":"RUNNING"},
  {"assetType":"compute.googleapis.com/Instance","name":"api","location":"us-east1-b","state":"RUNNING"},
  {"assetType":"compute.googleapis.com/Instance","name":"db","location":"us-east1-b","state":"TERMINATED"},
  {"assetType":"compute.googleapis.com/Instance","name":"batch","location":"us-east1-b"},
  {"assetType":"compute.googleapis.com/Firewall","name":"allow-https","location":"global"}
]
EOF
  run -0 --separate-stderr scripts/resources/inventory.py --service=compute
  grep -Fx -- --page-size=500 "$CALLS"
  grep -Fx -- '--asset-types=^compute\.googleapis\.com/.*' "$CALLS"
  diff -ub - <(echo "$output") <<'EOF'
Project  sample-project

TYPE      NAME         LOCATION    STATE
Firewall  allow-https  global      -
Instance  api          us-east1-b  RUNNING
Instance  batch        us-east1-b  -
Instance  db           us-east1-b  TERMINATED
Instance  web          us-east1-b  RUNNING
EOF
}

@test "resources distinguishes equally named resources in different namespaces" {
  cat >"$ASSETS" <<'EOF'
[
  {"assetType":"apps.k8s.io/Deployment","name":"namespaces/production/deployments/web","displayName":"web"},
  {"assetType":"apps.k8s.io/Deployment","name":"namespaces/staging/deployments/web","displayName":"web"}
]
EOF
  run -0 --separate-stderr scripts/resources/inventory.py --service=apps.k8s.io
  grep -Fx -- '--asset-types=^apps\.k8s\.io/.*' "$CALLS"
  grep -F 'namespaces/production/deployments/web' <<<"$output"
  grep -F 'namespaces/staging/deployments/web' <<<"$output"
}

@test "resources identifies an empty service search" {
  run -0 --separate-stderr scripts/resources/inventory.py --service=run
  grep -Fx 'No resources found for run.' <<<"$output"
}

@test "resources rejects conflicting modes, service patterns and missing projects before searching" {
  run -2 scripts/resources/inventory.py --all --service=run
  run -2 scripts/resources/inventory.py --service=
  run -2 scripts/resources/inventory.py '--service=.*'
  CLOUDSDK_CORE_PROJECT='' run -2 --separate-stderr scripts/resources/inventory.py
  grep -F 'gcp use' <<<"$stderr"
  [[ ! -e $CALLS ]]
}

@test "resources preserves gcloud errors and never prints an incomplete report" {
  for failure in PERMISSION_DENIED SERVICE_DISABLED; do
    FAILURE=$failure run -3 --separate-stderr scripts/resources/inventory.py
    [[ $stderr == "$failure" && -z $output ]]
  done
}
