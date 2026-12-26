#!/usr/bin/env bats

# Run the probe of the status task with the real gcloud and kubectl of the container, on disposable
# credential and kubeconfig directories, so no test reads or writes the shared volumes.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export HOME="$BATS_TEST_TMPDIR/home" CLOUDSDK_CONFIG="$BATS_TEST_TMPDIR/gcloud"
  export GOOGLE_APPLICATION_CREDENTIALS="$CLOUDSDK_CONFIG/application_default_credentials.json"
  mkdir -p "$HOME/.kube/targets" "$CLOUDSDK_CONFIG"
}

@test "with nobody signed in, the probe finds no account, no credentials and no context" {
  # An account in the configuration without credentials is not a sign-in.
  gcloud config set account someone@example.com 2>/dev/null
  run -0 --separate-stderr bash scripts/status/probe.sh foo-dev
  diff -u - <(echo "$output") <<'EOF'
account=
adc=no
context=
EOF
}

@test "the probe reads the credentials file and the current context of the target only" {
  echo '{}' >"$GOOGLE_APPLICATION_CREDENTIALS"
  KUBECONFIG="$HOME/.kube/targets/foo-dev" kubectl config set-context dev-context >/dev/null
  KUBECONFIG="$HOME/.kube/targets/foo-dev" kubectl config use-context dev-context >/dev/null
  KUBECONFIG="$HOME/.kube/targets/foo-prod" kubectl config set-context prod-context >/dev/null
  KUBECONFIG="$HOME/.kube/targets/foo-prod" kubectl config use-context prod-context >/dev/null
  run -0 --separate-stderr bash scripts/status/probe.sh foo-dev
  diff -u - <(echo "$output") <<'EOF'
account=
adc=yes
context=dev-context
EOF
  # Without a target there is no kubeconfig to read.
  run -0 --separate-stderr bash scripts/status/probe.sh ''
  diff -u - <(echo "$output") <<'EOF'
account=
adc=yes
EOF
}
