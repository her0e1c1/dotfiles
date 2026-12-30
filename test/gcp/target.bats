#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  launcher="$BATS_TEST_DIRNAME/../../gcp/run.sh"
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR"
  export PATH="$BATS_TEST_DIRNAME/bin:$PATH"
  cd -- "$HOME" || return
  unset GCP_TARGET CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  mkdir -p .config/gcp
  printf '%s\n' 'GOOGLE_CLOUD_PROJECT="dev-project"' COMPOSE_PROJECT_NAME=other CLOUDSDK_CORE_PROJECT=other-project >.config/gcp/foo-dev.env
  echo GOOGLE_CLOUD_PROJECT=prod-project >.config/gcp/foo-prod.env
}

@test "the launcher in the tests mounts scratch space in place of the sign-in and kubeconfig" {
  # shellcheck disable=SC2016
  run -0 --separate-stderr "$launcher" awk '$2 ~ /^\/(config\/gcloud|root\/\.kube)$/ { print $2, $3 }' /proc/mounts
  diff -u <(printf '%s\n' '/config/gcloud tmpfs' '/root/.kube tmpfs') <(sort <<<"$output")
}

@test "each target selects its own project and kubeconfig" {
  export GOOGLE_CLOUD_PROJECT=wrong-project
  GCP_TARGET=foo-dev run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG
  diff -u <(printf '%s\n' dev-project /root/.kube/targets/foo-dev) <(echo "$output")
  GCP_TARGET=foo-prod run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG
  diff -u <(printf '%s\n' prod-project /root/.kube/targets/foo-prod) <(echo "$output")
}

@test "two targets with the same project keep their own kubeconfig and settings" {
  printf '%s\n' GOOGLE_CLOUD_PROJECT=shared-project CLUSTER_NAME=main >.config/gcp/dev.env
  printf '%s\n' GOOGLE_CLOUD_PROJECT=shared-project CLUSTER_NAME=batch >.config/gcp/dev-batch.env
  GCP_TARGET=dev run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG CLUSTER_NAME
  diff -u <(printf '%s\n' shared-project /root/.kube/targets/dev main) <(echo "$output")
  GCP_TARGET=dev-batch run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG CLUSTER_NAME
  diff -u <(printf '%s\n' shared-project /root/.kube/targets/dev-batch batch) <(echo "$output")
}

@test "a target without a project stops and says how to set it, even when the shell exports one" {
  touch .config/gcp/dev.env
  GOOGLE_CLOUD_PROJECT=wrong-project GCP_TARGET=dev run ! --separate-stderr "$launcher" gcloud version
  grep -F 'GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit' <<<"$stderr"
}

@test "a target passes its script settings and ignores the exported ones" {
  printf '%s\n' CLUSTER_NAME=dev-cluster LOCATION=asia-northeast1-a >>.config/gcp/foo-dev.env
  export CLUSTER_NAME=wrong-cluster LOCATION=wrong-zone INSTANCE_NAME=wrong-instance BILLING_TABLE=wrong-table
  GCP_TARGET=foo-dev run -0 --separate-stderr "$launcher" bash -c 'echo "$CLUSTER_NAME $LOCATION ${INSTANCE_NAME-unset} ${BILLING_TABLE-unset}"'
  [[ $output == 'dev-cluster asia-northeast1-a unset unset' ]]
  GCP_TARGET=foo-prod run -0 --separate-stderr "$launcher" bash -c 'echo "${CLUSTER_NAME-unset} ${LOCATION-unset}"'
  [[ $output == 'unset unset' ]]
}

@test "only the selected target file can enable the delete command" {
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_DIRNAME/../..:$HOME"
  ln -s "$(cd "$BATS_TEST_DIRNAME/../.." && pwd -P)" "$HOME/dotfiles"
  delete="$HOME/dotfiles/home/.local/bin/google_cloud_platform_delete"
  echo DELETE_ENABLED=ON >>.config/gcp/foo-dev.env
  GCP_TARGET=foo-prod DELETE_ENABLED=ON run ! "$delete" gcs-prefix gs://my-bucket/tmp/
  grep -F 'DELETE_ENABLED=ON' <<<"$output"
  grep -F 'gcp target edit foo-prod' <<<"$output"
  GCP_TARGET=foo-dev DELETE_ENABLED=OFF run ! "$delete" gcs-prefix gs://my-bucket/tmp/
  grep -F "do not currently have an active account" <<<"$output"
  for task in project default-network artifacts pubsub secretmanager cloudrun; do
    GCP_TARGET=foo-prod DELETE_ENABLED=ON run ! "$delete" "$task"
    grep -F 'DELETE_ENABLED=ON' <<<"$output"
    GCP_TARGET=foo-dev DELETE_ENABLED=OFF run ! "$delete" "$task"
    grep -F 'No active account' <<<"$output"
  done
}

@test "an exported project wins over the target" {
  GCP_TARGET=foo-dev CLOUDSDK_CORE_PROJECT=staging run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT
  [[ $output == staging ]]
}

@test "without a target, gcloud uses no saved project" {
  run ! --separate-stderr "$launcher" gcloud config get-value project
  grep -F 'gcp use' <<<"$stderr"
  [[ -z $output ]]
}

@test "without a target, kubectl has no cluster and cannot save one" {
  run ! --separate-stderr "$launcher" kubectl config current-context
  grep -F 'gcp use' <<<"$stderr"
  run ! --separate-stderr "$launcher" kubectl config set-context leftover
}

@test "a target without a file stops and says how to add it" {
  GCP_TARGET=missing run -2 --separate-stderr "$launcher" gcloud version
  grep -F 'gcp target add missing' <<<"$stderr"
}

stub_docker() {
  mkdir bin
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "$* project=${CLOUDSDK_CORE_PROJECT-unset}"\n' >bin/docker
  chmod +x bin/docker
  export PATH="$PWD/bin:$PATH"
}

@test "sign-in needs no target file and gets no project" {
  stub_docker
  for target in '' missing foo-dev; do
    GCP_TARGET=$target run -0 --separate-stderr "$launcher" gcloud auth login
    grep -F -- '--env-file /dev/null' <<<"$output"
    grep -F 'gcloud auth login project=unset' <<<"$output"
    [[ -z $stderr ]] || return
  done
}

@test "Compose shows image pulls before both sign-in prompts and stays quiet for other commands" {
  stub_docker
  run -0 "$launcher" gcloud auth login --no-launch-browser
  [[ $output != *' -q '* ]] || return
  run -0 "$launcher" gcloud auth application-default login --no-launch-browser
  [[ $output != *' -q '* ]] || return
  run -0 "$launcher" gcloud auth list
  grep -F ' -q ' <<<"$output"
  run -0 "$launcher" gcloud version
  grep -F ' -q ' <<<"$output"
}

@test "Compose gets a terminal only when stdin, stdout and stderr all are one" {
  mkdir bin
  printf '#!/bin/sh\necho "$*" >"%s/docker-args"\n' "$PWD" >bin/docker
  chmod +x bin/docker
  export PATH="$PWD/bin:$PATH"
  in_terminal() {
    if [[ $OSTYPE == darwin* ]]; then
      script -q /dev/null sh -c "$1" </dev/null
    else
      script -qec "$1" /dev/null </dev/null
    fi
    cat docker-args
  }
  run -0 in_terminal "$launcher gcloud version"
  [[ $output != *' -T '* ]] || return
  for command in "$launcher kubectl get nosuch 2>errors.log" "$launcher gcloud auth login 2>errors.log" \
    "$launcher gcloud version >out.log" "echo x | $launcher kubectl apply -f -"; do
    run -0 in_terminal "$command"
    grep -F -- ' -T ' <<<"$output"
  done
  run -0 "$launcher" gcloud version
  grep -F -- ' -T ' docker-args
}

@test "the exported project and configuration reach the command" {
  export CLOUDSDK_CORE_PROJECT=staging CLOUDSDK_ACTIVE_CONFIG_NAME=other
  run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  [[ $output == $'staging\nother' ]]
}

@test "kubectl and k9s stop when KUBECONFIG selects another file" {
  export KUBECONFIG="$PWD/staging.yaml"
  for command in kubectl k9s; do
    run ! --separate-stderr "$launcher" "$command" version
    grep -F -- --kubeconfig <<<"$stderr"
  done
}

@test "an empty KUBECONFIG means the default, as in kubectl" {
  KUBECONFIG='' run -0 "$launcher" kubectl version --client
}
