#!/usr/bin/env bats

# Test authorize-network.sh. The update replaces the whole list of authorized networks, so a wrong
# one locks other people out of the cluster.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  # Use only the stub CLI and a disposable credential directory.
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR"
  export CLOUDSDK_CORE_PROJECT=test-project GKE_LOCATION=test-zone CLUSTER_NAME=test-cluster
  export PATH="$BATS_TEST_TMPDIR:$PATH"
  cat >"$BATS_TEST_TMPDIR/curl" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
cd "$CLOUDSDK_CONFIG"
if [[ $* == *https://api.ipify.org* ]]; then
  echo 192.0.2.10
  exit
fi
echo "$*" >curl-args
[[ $* == *"-X PUT"*" https://container.googleapis.com/v1/projects/test-project/locations/test-zone/clusters/test-cluster" ]]
grep -Fxq 'Authorization: Bearer stub-token'
if [[ -n ${update_error:-} ]]; then
  echo "$update_error"
  exit 22
fi
# Like the API, reject a request that was made for another version of the cluster.
perl -MJSON::PP -e '
  my ($json) = grep { /^\{/ } @ARGV;
  my $update = decode_json($json)->{update};
  open my $file, "<", "cluster.json";
  if ($update->{etag} ne decode_json(<$file>)->{etag}) {
    print q({"error": {"code": 409, "status": "ABORTED"}});
    exit 22;
  }
  open $file, ">", "cluster.json";
  print $file encode_json({ etag => "2", controlPlaneEndpointsConfig => $update->{desiredControlPlaneEndpointsConfig} });
' -- "$@"
touch update
# The record becomes unwritable after the script has checked it.
[[ -z ${break_record:-} ]] || { rm -f "$state" && mkdir "$state"; }
echo '{"name": "operation-1", "status": "RUNNING"}'
EOF
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
cd "$CLOUDSDK_CONFIG"
case "$*" in
  "container clusters describe test-cluster --project test-project --location test-zone --format=json"*)
    cat cluster.json
    # Another writer changes the cluster right after this read.
    [[ ! -f changed.json ]] || mv changed.json cluster.json
    ;;
  "auth print-access-token") echo stub-token ;;
  "container operations wait operation-1 --project test-project --location test-zone")
    echo 'name: operation-1'
    [[ -z ${operation_error:-} ]] || exit 1
    ;;
  *) exit 1 ;;
esac
EOF
  chmod +x "$BATS_TEST_TMPDIR/curl" "$BATS_TEST_TMPDIR/gcloud"

  # The script authorized 192.0.2.1 last time. The current IP is 192.0.2.10.
  export state="$CLOUDSDK_CONFIG/authorized-cidr/test-project_test-zone_test-cluster"
  mkdir "$CLOUDSDK_CONFIG/authorized-cidr"
  echo '192.0.2.1/32' >"$state"
  cluster '"enabled": true, "cidrBlocks": [{"cidrBlock": "198.51.100.0/24", "displayName": "tokyo office"}, {"cidrBlock": "192.0.2.1/32"}]'

  # The stubs create this file when the script updates the cluster.
  update="$CLOUDSDK_CONFIG/update"
}

# Set the authorized networks that the cluster reports, and its etag.
cluster() {
  printf '{"etag": "%s", "controlPlaneEndpointsConfig": {"ipEndpointsConfig": {"authorizedNetworksConfig": {%s}}}}\n' \
    "${2:-1}" "$1" >"$CLOUDSDK_CONFIG/${3:-cluster.json}"
}

# Print each CIDR on the cluster with its display name.
networks() {
  perl -MJSON::PP -0777 -ne '
    print join(" ", grep { defined } @$_{qw(cidrBlock displayName)}), "\n"
      for @{decode_json($_)->{controlPlaneEndpointsConfig}{ipEndpointsConfig}{authorizedNetworksConfig}{cidrBlocks}};
  ' <"$CLOUDSDK_CONFIG/cluster.json"
}

authorize() {
  bash scripts/gke/authorize-network.sh "$@"
}

@test "an unknown option stops before the cluster is read" {
  run -2 authorize --dryrun
  [[ $output == Usage:* && ! -f $update ]]
}

@test "--dry-run shows the change without making it" {
  preview=$(authorize --dry-run)
  [[ $preview == *test-project/test-zone/test-cluster* ]]
  [[ $preview == *"Add 192.0.2.10/32"* && $preview == *"Remove 192.0.2.1/32"* ]]
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "a failed read changes nothing" {
  rm "$CLOUDSDK_CONFIG/cluster.json"
  run ! authorize
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "a list that changed before the update is left alone" {
  cluster '"enabled": true, "cidrBlocks": [{"cidrBlock": "203.0.113.0/24", "displayName": "new office"}]' 2 changed.json
  run ! authorize
  [[ $output == *"Run again with --dry-run"* ]]
  [[ $(networks) == "203.0.113.0/24 new office" && $(<"$state") == 192.0.2.1/32 ]]
}

@test "the current IP replaces the previous one and other networks keep their names" {
  authorize
  [[ $(networks) == $'198.51.100.0/24 tokyo office\n192.0.2.10/32' ]]
  [[ $(<"$state") == 192.0.2.10/32 ]]
}

@test "the update keeps the other settings of the authorized networks" {
  cluster '"enabled": true, "gcpPublicCidrsAccessEnabled": false, "privateEndpointEnforcementEnabled": true'
  authorize
  grep -F '"gcpPublicCidrsAccessEnabled":false' "$CLOUDSDK_CONFIG/cluster.json"
  grep -F '"privateEndpointEnforcementEnabled":true' "$CLOUDSDK_CONFIG/cluster.json"
}

@test "the access token stays out of the output and the arguments of curl" {
  run -0 authorize
  [[ $output != *stub-token* ]]
  run ! grep -F stub-token "$CLOUDSDK_CONFIG/curl-args"
}

@test "an authorized current IP keeps our own record" {
  cluster '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
  echo '192.0.2.10/32' >"$state"
  authorize
  [[ ! -f $update && $(<"$state") == 192.0.2.10/32 ]]
}

@test "an authorized current IP forgets a stale record" {
  cluster '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
  authorize
  [[ ! -f $state && ! -f $update ]]
}

@test "--dry-run keeps a stale record" {
  cluster '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
  authorize --dry-run
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "the old CIDR stays when it now belongs to another user" {
  rm "$state"
  cluster '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}]'
  authorize
  [[ $(networks) == $'192.0.2.1/32\n192.0.2.10/32' ]]
}

@test "an empty list gets just the current IP" {
  cluster '"enabled": true'
  authorize
  [[ $(networks) == 192.0.2.10/32 ]]
}

@test "a cluster that restricts no network is left alone" {
  # The API leaves out a field that the cluster does not set.
  for config in '' '"enabled": false'; do
    cluster "$config"
    run -0 authorize --dry-run
    [[ $output == *"disabled on cluster test-project/test-zone/test-cluster"* && $output != *Add* ]]
    [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
  done

  # The list no longer holds our CIDR, so a later run must not remove it if someone else adds it back.
  run -0 authorize
  [[ $output == *"disabled on cluster test-project/test-zone/test-cluster"* ]]
  [[ ! -f $update && ! -f $state ]]
}

@test "a record that cannot be written stops before the update" {
  # A regular file takes the place of the directory for the records.
  rm -r "$CLOUDSDK_CONFIG/authorized-cidr"
  echo keep >"$CLOUDSDK_CONFIG/authorized-cidr"
  run ! authorize
  [[ $output == *"$state"*"was not changed"* ]]
  [[ ! -f $update && $(<"$CLOUDSDK_CONFIG/authorized-cidr") == keep ]]

  # A directory takes the place of the record.
  rm "$CLOUDSDK_CONFIG/authorized-cidr"
  mkdir -p "$state"
  run ! authorize
  [[ $output == *"$state"*"was not changed"* && ! -f $update ]]
}

@test "--dry-run writes no record" {
  rm -r "$CLOUDSDK_CONFIG/authorized-cidr"
  run -0 authorize --dry-run
  [[ $output == *"Add 192.0.2.10/32"* && ! -e $CLOUDSDK_CONFIG/authorized-cidr ]]
}

@test "a rejected update keeps the record" {
  update_error='{"error": {"code": 403, "status": "PERMISSION_DENIED"}}' run ! authorize
  [[ $output == *PERMISSION_DENIED*test-project/test-zone/test-cluster* ]]
  [[ $(<"$state") == 192.0.2.1/32 && $(ls "$CLOUDSDK_CONFIG/authorized-cidr") == "${state##*/}" ]]
}

@test "an update that fails after GKE accepts it keeps the record and shows how to correct it" {
  operation_error=1 run ! authorize
  [[ $output == *test-project/test-zone/test-cluster*"echo 192.0.2.10/32 >$state"* ]]
  [[ $(<"$state") == 192.0.2.1/32 && $(ls "$CLOUDSDK_CONFIG/authorized-cidr") == "${state##*/}" ]]
}

@test "a failed save after the update shows how to correct the record" {
  break_record=1 run ! authorize
  [[ $(networks) == *192.0.2.10/32 ]]
  [[ $output == *test-project/test-zone/test-cluster*"echo 192.0.2.10/32 >$state"* ]]
}
