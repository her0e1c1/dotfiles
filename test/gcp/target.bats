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
  echo 'project = "dev-project"' >.config/gcp/foo-dev.toml
  echo 'project = "prod-project"' >.config/gcp/foo-prod.toml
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
  printf '%s\n' 'project = "shared-project"' 'gke.cluster = "main"' >.config/gcp/dev.toml
  printf '%s\n' 'project = "shared-project"' 'gke.cluster = "batch"' >.config/gcp/dev-batch.toml
  GCP_TARGET=dev run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG CLUSTER_NAME
  diff -u <(printf '%s\n' shared-project /root/.kube/targets/dev main) <(echo "$output")
  GCP_TARGET=dev-batch run -0 --separate-stderr "$launcher" printenv CLOUDSDK_CORE_PROJECT KUBECONFIG CLUSTER_NAME
  diff -u <(printf '%s\n' shared-project /root/.kube/targets/dev-batch batch) <(echo "$output")
}

@test "a target without a project stops and says how to set it, even when the shell exports one" {
  touch .config/gcp/dev.toml
  GOOGLE_CLOUD_PROJECT=wrong-project GCP_TARGET=dev run ! --separate-stderr "$launcher" gcloud version
  grep -F 'project is required. Set it with gcp edit-target' <<<"$stderr"
}

@test "a target passes its script settings and ignores the exported ones" {
  echo 'gke.cluster = "dev-cluster"' >>.config/gcp/foo-dev.toml
  export CLUSTER_NAME=wrong-cluster INSTANCE_NAME=wrong-instance BILLING_TABLE=wrong-table
  GCP_TARGET=foo-dev run -0 --separate-stderr "$launcher" bash -c 'echo "$CLUSTER_NAME ${INSTANCE_NAME-unset} ${BILLING_TABLE-unset}"'
  [[ $output == 'dev-cluster unset unset' ]]
  GCP_TARGET=foo-prod run -0 --separate-stderr "$launcher" bash -c 'echo "${CLUSTER_NAME-unset}"'
  [[ $output == unset ]]
}

@test "each launch reads the edited TOML without creating a dotenv file or sharing MySQL credentials" {
  export GCP_TARGET=foo-dev MYSQL_PWD=wrong-password
  mkdir work
  cd work || return
  echo 'DEFAULT_LOCATION=wrong-location' >.env
  for location in asia-northeast1 asia-northeast2; do
    printf 'project = "dev-project"\nlocation = "%s"\nsql.password = "demo-secret"\n' "$location" >"$HOME/.config/gcp/foo-dev.toml"
    run -0 --separate-stderr "$launcher" bash -c 'echo "$DEFAULT_LOCATION ${MYSQL_PWD-unset}"'
    [[ $output == "$location unset" ]] || return
    [[ ! -e $HOME/.config/gcp/foo-dev.env ]] || return
  done
}

@test "a malformed target or invalid setting cannot start Docker or print a password" {
  stub_docker
  for setting in 'sql.user = "demo-secret' 'delete_enabled = "true"' 'PROJECT = "other-project"' \
    'sql.passwrod = "demo-secret"' 'location = 2' 'cb.api.substitutions._lower = "bad"'; do
    printf '%s\n' 'project = "dev-project"' 'sql.password = "demo-secret"' "$setting" >.config/gcp/foo-dev.toml
    GCP_TARGET=foo-dev run ! --separate-stderr "$launcher" gcloud version
    [[ -z $output && -n $stderr && $stderr != *demo-secret* ]] || return
  done
}

@test "only the selected target file can enable the delete command" {
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_DIRNAME/../..:$HOME"
  ln -s "$(cd "$BATS_TEST_DIRNAME/../.." && pwd -P)" "$HOME/dotfiles"
  delete="$HOME/dotfiles/home/.local/bin/google_cloud_platform_delete"
  echo 'delete_enabled = true' >>.config/gcp/foo-dev.toml
  GCP_TARGET=foo-prod DELETE_ENABLED=ON run ! "$delete" gcs-prefix gs://my-bucket/tmp/
  grep -F 'delete_enabled = true' <<<"$output"
  grep -F 'gcp edit-target foo-prod' <<<"$output"
  GCP_TARGET=foo-dev DELETE_ENABLED=OFF run ! "$delete" gcs-prefix gs://my-bucket/tmp/
  grep -F "do not currently have an active account" <<<"$output"
  for task in project default-network artifacts pubsub secretmanager; do
    GCP_TARGET=foo-prod DELETE_ENABLED=ON run ! "$delete" "$task"
    grep -F 'delete_enabled = true' <<<"$output"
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
  grep -F 'gcp_use' <<<"$stderr"
  [[ -z $output ]]
}

@test "without a target, kubectl has no cluster and cannot save one" {
  run ! --separate-stderr "$launcher" kubectl config current-context
  grep -F 'gcp_use' <<<"$stderr"
  run ! --separate-stderr "$launcher" kubectl config set-context leftover
}

@test "a target without a file stops and says how to add it" {
  GCP_TARGET=missing run -2 --separate-stderr "$launcher" gcloud version
  grep -F 'gcp add-target missing --project' <<<"$stderr"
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
