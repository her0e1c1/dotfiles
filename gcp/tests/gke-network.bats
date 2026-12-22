#!/usr/bin/env bats

# Test authorize-network.sh. The update replaces the whole list of authorized networks, so a wrong
# one locks other people out of the cluster.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  # Use only the stub CLI and a disposable credential directory.
  export CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR"
  export CLOUDSDK_CORE_PROJECT=test-project GKE_LOCATION=test-zone CLUSTER_NAME=test-cluster
  export PATH="$BATS_TEST_TMPDIR:$PATH"
  cat >"$BATS_TEST_TMPDIR/curl" <<'EOF'
#!/usr/bin/env bash
echo 192.0.2.10
EOF
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
cd "$CLOUDSDK_CONFIG"
[[ $* != *masterAuthorizedNetworksConfig.enabled* ]] || printf '%s\t' "$enabled"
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
  chmod +x "$BATS_TEST_TMPDIR/curl" "$BATS_TEST_TMPDIR/gcloud"

  # The script authorized 192.0.2.1 last time. The current IP is 192.0.2.10.
  state="$CLOUDSDK_CONFIG/authorized-cidr/test-project_test-zone_test-cluster"
  mkdir "$CLOUDSDK_CONFIG/authorized-cidr"
  echo '192.0.2.1/32' >"$state"
  # The cluster blocks every address outside its list.
  export enabled=True
  # The networks that the cluster reports before the update, and again right before writing it.
  export first='198.51.100.0/24;192.0.2.1/32'
  export second="$first"

  update="$CLOUDSDK_CONFIG/update"
  update_command='container clusters update test-cluster --project test-project --location test-zone --enable-master-authorized-networks --master-authorized-networks'
}

authorize() {
  bash scripts/gke/authorize-network.sh "$@"
}

@test "an unknown option stops before the cluster is read" {
  run ! authorize --dryrun
  [[ ! -f $CLOUDSDK_CONFIG/read && ! -f $update ]]
}

@test "--dry-run shows the change without making it" {
  second=fail
  preview=$(authorize --dry-run)
  [[ $preview == *test-project/test-zone/test-cluster* ]]
  [[ $preview == *"Add 192.0.2.10/32"* && $preview == *"Remove 192.0.2.1/32"* ]]
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "a failed first read changes nothing" {
  first=fail run ! authorize
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "a failed read right before the update changes nothing" {
  second=fail run ! authorize
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "a list that changed before the update is left alone" {
  second="$first;203.0.113.0/24" run ! authorize
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "the current IP replaces the previous one and other networks stay" {
  authorize
  grep -Fx "$update_command 198.51.100.0/24,192.0.2.10/32" "$update"
  [[ $(<"$state") == 192.0.2.10/32 ]]
}

@test "an authorized current IP keeps our own record" {
  first='192.0.2.10/32'
  echo '192.0.2.10/32' >"$state"
  authorize
  [[ ! -f $update && $(<"$state") == 192.0.2.10/32 ]]
}

@test "an authorized current IP forgets a stale record" {
  first='192.0.2.10/32'
  authorize
  [[ ! -f $state && ! -f $update ]]
}

@test "--dry-run keeps a stale record" {
  first='192.0.2.10/32'
  authorize --dry-run
  [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
}

@test "the old CIDR stays when it now belongs to another user" {
  rm "$state"
  first='192.0.2.1/32'
  second="$first"
  authorize
  grep -F '192.0.2.1/32,192.0.2.10/32' "$update"
}

@test "an empty list gets just the current IP" {
  first=''
  second=''
  authorize
  grep -Fx "$update_command 192.0.2.10/32" "$update"
}

@test "a cluster that restricts no network is left alone" {
  first=''
  # gcloud prints nothing for a field that the cluster does not set.
  for enabled in '' False; do
    run -0 authorize --dry-run
    [[ $output == *"disabled on cluster test-project/test-zone/test-cluster"* && $output != *Add* ]]
    [[ ! -f $update && $(<"$state") == 192.0.2.1/32 ]]
  done

  # The list no longer holds our CIDR, so a later run must not remove it if someone else adds it back.
  run -0 authorize
  [[ $output == *"disabled on cluster test-project/test-zone/test-cluster"* ]]
  [[ ! -f $update && ! -f $state ]]
}
