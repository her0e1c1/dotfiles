#!/usr/bin/env bats
# The launcher runs on the host. The container runs every file without this tag.
# bats file_tags=host

# The official tools let the shell choose the project and the cluster. The launcher must follow that
# choice or stop, never run the command against another target.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  # Docker finds its endpoint through its own config. Without ~/dotfiles, run.sh must use its own checkout.
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR"
  cd -- "$HOME" || return
  unset GCP_TARGET CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  mkdir -p .config/gcp
  # Compose accepts quotes, and another project name must not change the volumes.
  printf '%s\n' 'GOOGLE_CLOUD_PROJECT="dev-project"' COMPOSE_PROJECT_NAME=other >.config/gcp/foo-dev.env
  echo GOOGLE_CLOUD_PROJECT=prod-project >.config/gcp/foo-prod.env
}

# These tests share the volumes with the user's commands, so they never write to them.

@test "each target selects its own project and kubeconfig" {
  export GOOGLE_CLOUD_PROJECT=wrong-project
  GCP_TARGET=foo-dev run -0 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG
  diff -u <(printf '%s\n' dev-project /root/.kube/targets/foo-dev) <(echo "$output")
  GCP_TARGET=foo-prod run -0 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG
  diff -u <(printf '%s\n' prod-project /root/.kube/targets/foo-prod) <(echo "$output")
}

@test "a target passes its script settings and ignores the exported ones" {
  echo CLUSTER_NAME=dev-cluster >>.config/gcp/foo-dev.env
  export CLUSTER_NAME=wrong-cluster INSTANCE_NAME=wrong-instance
  GCP_TARGET=foo-dev run -0 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" bash -c 'echo "$CLUSTER_NAME ${INSTANCE_NAME-unset}"'
  [[ $output == 'dev-cluster unset' ]]
}

@test "an exported project wins over the target" {
  GCP_TARGET=foo-dev CLOUDSDK_CORE_PROJECT=staging run -0 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" printenv CLOUDSDK_CORE_PROJECT
  [[ $output == staging ]]
}

@test "without a target, gcloud uses no saved project" {
  run ! --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" gcloud config get-value project
  grep -F 'gcloud_projects' <<<"$stderr"
  [[ -z $output ]]
}

@test "without a target, kubectl has no cluster and cannot save one" {
  run ! --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" kubectl config current-context
  grep -F 'gcloud_projects' <<<"$stderr"
  run ! --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" kubectl config set-context leftover
}

@test "a target without a file stops and says how to add it" {
  GCP_TARGET=missing run -2 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" gcloud version
  grep -F 'mise run add-target missing' <<<"$stderr"
}

@test "sign-in needs no target file and gets no project" {
  # Print what reaches Docker, so no test signs in.
  mkdir bin
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "$* project=${CLOUDSDK_CORE_PROJECT-unset}"\n' >bin/docker
  chmod +x bin/docker
  for target in '' missing foo-dev; do
    GCP_TARGET=$target PATH="$PWD/bin:$PATH" run -0 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" gcloud auth login
    grep -F -- '--env-file /dev/null' <<<"$output"
    grep -F 'gcloud auth login project=unset' <<<"$output"
    [[ -z $stderr ]] || return
  done
}

@test "the exported project and configuration reach the command" {
  export CLOUDSDK_CORE_PROJECT=staging CLOUDSDK_ACTIVE_CONFIG_NAME=other
  run -0 --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" printenv CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  [[ $output == $'staging\nother' ]]
}

@test "kubectl and k9s stop when KUBECONFIG selects another file" {
  export KUBECONFIG="$PWD/staging.yaml"
  for command in kubectl k9s; do
    run ! --separate-stderr "$BATS_TEST_DIRNAME/../run.sh" "$command" version
    grep -F -- --kubeconfig <<<"$stderr"
  done
}

@test "an empty KUBECONFIG means the default, as in kubectl" {
  KUBECONFIG='' run -0 "$BATS_TEST_DIRNAME/../run.sh" kubectl version --client
}
