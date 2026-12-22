#!/usr/bin/env bash
set -euo pipefail

# Use only the stub CLI and a disposable credential directory.
CLOUDSDK_CONFIG="$(mktemp -d)"
trap 'rm -rf "$CLOUDSDK_CONFIG"' EXIT
export CLOUDSDK_CONFIG CLOUDSDK_CORE_PROJECT=test-project GKE_LOCATION=test-zone CLUSTER_NAME=test-cluster
export PATH="$CLOUDSDK_CONFIG:$PATH"
cat >"$CLOUDSDK_CONFIG/curl" <<'EOF'
#!/usr/bin/env bash
echo 192.0.2.10
EOF
cat >"$CLOUDSDK_CONFIG/gcloud" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
cd "$CLOUDSDK_CONFIG"
case "$*" in
  "container clusters describe test-cluster --project test-project --location test-zone "*)
    if [[ -f read ]]; then
      [[ $second != fail ]] || exit 1
      echo "$second"
    else
      touch read
      [[ $first != fail ]] || exit 1
      echo "$first"
    fi
    ;;
  "container clusters update "*)
    echo "$*" >update
    ;;
  *) exit 1 ;;
esac
EOF
chmod +x "$CLOUDSDK_CONFIG/curl" "$CLOUDSDK_CONFIG/gcloud"

state="$CLOUDSDK_CONFIG/authorized-cidr/test-project_test-zone_test-cluster"
update="$CLOUDSDK_CONFIG/update"
mkdir "$CLOUDSDK_CONFIG/authorized-cidr"
echo '192.0.2.1/32' >"$state"
export first='198.51.100.0/24;192.0.2.1/32' second

authorize() {
  rm -f "$CLOUDSDK_CONFIG/read" "$update"
  bash scripts/gke/authorize-network.sh "$@"
}

second=fail
if authorize --dryrun; then
  exit 1
fi
[[ ! -f $CLOUDSDK_CONFIG/read && ! -f $update ]]
preview="$(authorize --dry-run)"
[[ $preview == *test-project/test-zone/test-cluster* ]]
[[ $preview == *"Add 192.0.2.10/32"* && $preview == *"Remove 192.0.2.1/32"* ]]
[[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]

# Neither read may fail or change the list before the update.
if first=fail authorize; then
  exit 1
fi
[[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
for second in fail "$first;203.0.113.0/24"; do
  if authorize; then
    exit 1
  fi
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
done

second="$first"
authorize
command_prefix='container clusters update test-cluster --project test-project --location test-zone'
grep -Fxq "$command_prefix --enable-master-authorized-networks --master-authorized-networks 198.51.100.0/24,192.0.2.10/32" "$update"
[[ $(<"$state") == 192.0.2.10/32 ]]

# A no-op retains our own record but forgets a stale one, except in preview mode.
first='192.0.2.10/32'
authorize
[[ ! -f $update && $(<"$state") == 192.0.2.10/32 ]]
echo '192.0.2.1/32' >"$state"
authorize --dry-run
[[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
authorize
[[ ! -f $state && ! -f $update ]]

# The old CIDR now belongs to another user.
first='192.0.2.1/32'
second="$first"
authorize
grep -Fq '192.0.2.1/32,192.0.2.10/32' "$update"

# Starting from an empty list should add just our current IP.
first=''
second=''
authorize
grep -Fxq "$command_prefix --enable-master-authorized-networks --master-authorized-networks 192.0.2.10/32" "$update"
echo "GKE network checks passed"
