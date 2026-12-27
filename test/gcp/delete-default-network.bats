#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export GCP_TARGET=dev CLOUDSDK_CORE_PROJECT=demo-project DELETE_ENABLED=ON
  export CALLS="$BATS_TEST_TMPDIR/calls" ACCOUNT=user@example.com
  export SCOPE="--project=demo-project --account=$ACCOUNT --quiet"
  export NETWORK_PATH=/projects/demo-project/global/networks/default
  export NETWORK="https://www.googleapis.com/compute/v1$NETWORK_PATH"
  export DETAILS="$NETWORK"$'\tTrue\t' RULES=$'default-allow-icmp\ndefault-allow-ssh'
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo "$ACCOUNT" ;;
  "compute networks describe default $SCOPE --format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())")
    echo "$DETAILS"
    exit "${DESCRIBE_STATUS:-0}"
    ;;
  "compute project-info describe $SCOPE --format=value(xpnProjectStatus)")
    echo "${XPN_STATUS:-}"
    exit "${PROJECT_STATUS:-0}"
    ;;
  "compute instances list $SCOPE --flatten=networkInterfaces[] --filter=networkInterfaces.network~$NETWORK_PATH$ --format=value(name)")
    echo "${INSTANCES:-}"
    if [[ ${UNREACHABLE_ZONE:-} ]]; then
      echo "WARNING: $UNREACHABLE_ZONE is unreachable" >&2
      [[ ${CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR:-} != false ]] || exit 1
    fi
    exit "${INSTANCES_STATUS:-0}"
    ;;
  "compute firewall-rules list $SCOPE --filter=network~$NETWORK_PATH$ --format=value(name)")
    echo "$RULES"
    exit "${LIST_STATUS:-0}"
    ;;
  "compute firewall-rules delete "*) exit "${RULE_STATUS:-0}" ;;
  "compute networks delete default $SCOPE") exit "${NETWORK_STATUS:-0}" ;;
  *) exit 64 ;;
esac
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  in_prompted_terminal "bash delete/default-network.sh --execute"
}

@test "default-network enforces opt-in, target, terminal and project ID before any request" {
  DELETE_ENABLED=OFF run -1 bash delete/default-network.sh
  [[ $output == *'DELETE_ENABLED=ON'* ]]
  GCP_TARGET=prod run -1 execute <<<$'demo-project\ny'
  [[ $output == *'requires a target named dev, stg or staging'* ]]
  run -1 bash delete/default-network.sh --execute <<<$'demo-project\ny'
  [[ $output == *'interactive terminal'* ]]
  CLOUDSDK_CORE_PROJECT=123456789 run -1 bash delete/default-network.sh
  run -1 bash delete/default-network.sh other-network
  [[ ! -e $CALLS ]]
}

@test "preview identifies the account, default VPC, automatic subnets and remaining firewall rules" {
  GCP_TARGET=prod run -0 bash delete/default-network.sh
  [[ $output == *'Target: prod   Project: demo-project   Account: user@example.com'* ]]
  [[ $output == *"Network: $NETWORK"*'Firewall rules: default-allow-icmp default-allow-ssh'* ]]
  [[ $output == *'automatically created subnets'*'Dry run. Nothing deleted.'* ]]
  [[ $output != *'Type the project ID'* ]]
  run ! grep ' delete ' "$CALLS"
}

@test "an absent account, failed lookup or mismatched network stops before confirmation" {
  ACCOUNT='' run -1 execute <<<$'demo-project\ny'
  [[ $output == *'No active account'* ]]
  DESCRIBE_STATUS=3 run -3 execute <<<$'demo-project\ny'
  for network in '' "${NETWORK/demo-project/other-project}" "$NETWORK-other"; do
    DETAILS="$network"$'\tTrue\t' run -1 execute <<<$'demo-project\ny'
    [[ $output == *'Could not verify'* ]]
  done
  INSTANCES_STATUS=4 run -4 execute <<<$'demo-project\ny'
  LIST_STATUS=5 run -5 execute <<<$'demo-project\ny'
  PROJECT_STATUS=8 run -8 execute <<<$'demo-project\ny'
  [[ $output != *'Type the project ID'* ]]
  run ! grep ' delete ' "$CALLS"
}

@test "custom mode, peering, a VM or a nonstandard firewall rule prevents even partial deletion" {
  DETAILS="$NETWORK"$'\tFalse\t' run -1 execute <<<$'demo-project\ny'
  [[ $output == *'not in auto mode'* ]]
  DETAILS="${DETAILS}peer-a" run -1 execute <<<$'demo-project\ny'
  [[ $output == *'peer-a'* ]]
  INSTANCES=vm-a run -1 execute <<<$'demo-project\ny'
  [[ $output == *'vm-a'* ]]
  RULES="$RULES"$'\ndefault-allow-ssh-extra' run -1 execute <<<$'demo-project\ny'
  [[ $output == *'default-allow-ssh-extra'* && $output != *'Type the project ID'* ]]
  run ! grep ' delete ' "$CALLS"
}

@test "an unreachable zone stops before confirmation because its VMs cannot be checked" {
  UNREACHABLE_ZONE=zones/europe-west1-b run -1 execute <<<$'demo-project\ny'
  [[ $output == *'europe-west1-b is unreachable'* && $output != *'Type the project ID'* ]]
  run ! grep ' delete ' "$CALLS"
}

@test "a Shared VPC host project is refused because service project VMs are not listed" {
  XPN_STATUS=HOST run -1 execute <<<$'demo-project\ny'
  [[ $output == *'Shared VPC host project'*'Nothing deleted.'* && $output != *'Type the project ID'* ]]
  run ! grep ' delete ' "$CALLS"
  XPN_STATUS=UNSPECIFIED_XPN_PROJECT_STATUS run -0 bash delete/default-network.sh
}

@test "neither the rules nor the network are deleted without both confirmations" {
  run -1 execute <<<$'wrong-project\ny'
  [[ $output == *'Project ID did not match'* && $output != *'[y/N]'* ]]
  for answer in '' n yes ' y'; do
    run -1 execute <<<$'demo-project\n'"$answer"
    [[ $output == *'[y/N]'*'Cancelled. Nothing deleted.'* ]]
  done
  run ! grep ' delete ' "$CALLS"
}

@test "confirmation deletes only the listed rules then the default network under the displayed identity" {
  GCP_TARGET=staging RULES="$RULES"$'\ndefault-allow-internal\ndefault-allow-rdp' run -0 execute <<<$'demo-project\ny'
  [[ $output == *'will not be restored'*'Type the project ID'*'default network in demo-project? [y/N]'* ]]
  diff -u - <(grep ' delete ' "$CALLS") <<EOF
compute firewall-rules delete default-allow-icmp default-allow-ssh default-allow-internal default-allow-rdp $SCOPE
compute networks delete default $SCOPE
EOF
}

@test "when all default firewall rules are already gone, only the network is deleted" {
  GCP_TARGET=stg RULES='' run -0 execute <<<$'demo-project\nY'
  [[ $output == *'Firewall rules: (none)'* ]]
  diff -u <(echo "compute networks delete default $SCOPE") <(grep ' delete ' "$CALLS")
}

@test "a failed firewall deletion stops the batch and a network deletion failure is propagated" {
  RULE_STATUS=6 run -6 execute <<<$'demo-project\ny'
  diff -u <(echo "compute firewall-rules delete default-allow-icmp default-allow-ssh $SCOPE") <(grep ' delete ' "$CALLS")
  NETWORK_STATUS=7 run -7 execute <<<$'demo-project\ny'
}
