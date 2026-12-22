#!/usr/bin/env bats

# Use kubectl's real context lookup without a live Kubernetes API.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  export KUBECONFIG="$BATS_TEST_TMPDIR/config"
  export CLOUDSDK_CORE_PROJECT=demo-project GKE_LOCATION=asia-northeast1-a CLUSTER_NAME=demo-cluster
  export PATH="$BATS_TEST_TMPDIR:$PATH"
  cat >"$BATS_TEST_TMPDIR/k9s" <<'SCRIPT'
#!/usr/bin/env bash
echo "$*" >"$KUBECONFIG.args"
SCRIPT
  chmod +x "$BATS_TEST_TMPDIR/k9s"
  kubectl config set-context other
  kubectl config use-context other
}

@test "a missing context points to mise run gke and does not open k9s" {
  run ! --separate-stderr bash scripts/gke/k9s.sh
  [[ $stderr == *'mise run gke'* ]]
  [[ ! -f $KUBECONFIG.args ]]
}

@test "k9s opens the configured context and leaves the shared current context unchanged" {
  context=gke_demo-project_asia-northeast1-a_demo-cluster
  kubectl config set-context "$context"
  run -0 --separate-stderr bash scripts/gke/k9s.sh
  [[ $stderr == *demo-project/asia-northeast1-a/demo-cluster* ]]
  grep -Fx -- "--context $context" "$KUBECONFIG.args"
  [[ $(kubectl config current-context) == other ]]
}
