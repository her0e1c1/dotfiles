#!/usr/bin/env bats
# Compose runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Exercise Compose interpolation without reading the user's .env or starting services.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  cp compose.sh run.sh compose*.yaml "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export COMPOSE_PROJECT_NAME=wrong-project COMPOSE_FILE=missing.yaml
  export GOOGLE_CLOUD_PROJECT=wrong-project CLUSTER_NAME=wrong-cluster GKE_LOCATION=wrong-zone
  export INSTANCE_NAME=wrong-instance DEFAULT_LOCATION=wrong-region MYSQL_PWD=wrong-password
  export BACKUP_INSTANCE=wrong-source VERSION=wrong-version MACHINE_TYPE=wrong-tier
  export CLOUDSDK_CORE_PROJECT=wrong-project CLOUDSDK_ACTIVE_CONFIG_NAME=wrong-config
}

# Writes a .env with the project and cluster but no SQL settings.
configure_operations() {
  cat >.env <<'ENV'
COMPOSE_PROJECT_NAME=other-project
GOOGLE_CLOUD_PROJECT=demo-project
CLUSTER_NAME=demo-cluster
GKE_LOCATION=asia-northeast1-a
ENV
}

# In Bash 3.2, bats misses a false [[ ]] that is not the last command of a test, so keep it last or
# use a command such as grep or jq.

@test "the CLI needs no .env and loads only the gcloud service" {
  services=$(./compose.sh cli config --services)
  [[ $services == gcloud ]]
}

@test "sign-in ignores the exported project and configuration" {
  config=$(./compose.sh cli config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == null and .CLOUDSDK_ACTIVE_CONFIG_NAME == null' <<<"$config"
}

@test "the host commands keep the project and configuration that the shell exports" {
  # run.sh loads compose.yaml with these options.
  config=$(docker compose --env-file /dev/null -f compose.yaml config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "wrong-project" and .CLOUDSDK_ACTIVE_CONFIG_NAME == "wrong-config"' <<<"$config"
  unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  config=$(docker compose --env-file /dev/null -f compose.yaml config --format json)
  # Compose leaves a key without a value unset in the container.
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == null and .CLOUDSDK_ACTIVE_CONFIG_NAME == null' <<<"$config"
}

@test "the host commands stop instead of ignoring KUBECONFIG" {
  # Fail if run.sh reaches Docker.
  mkdir bin
  printf '#!/bin/sh\necho docker >&2\nexit 99\n' >bin/docker
  chmod +x bin/docker
  KUBECONFIG=$PWD/staging.yaml PATH=$PWD/bin:$PATH run -2 --separate-stderr ./run.sh kubectl get pods
  grep -F "KUBECONFIG=$PWD/staging.yaml is set" <<<"$stderr"
}

@test "operations use the project and cluster in .env, not the exported ones, and need no SQL settings" {
  configure_operations
  config=$(./compose.sh ops config --format json)
  jq -e '
    .name == "dev-gcp" and (.services | keys == ["gcloud"]) and
    (.services.gcloud.environment |
      .CLOUDSDK_CORE_PROJECT == "demo-project" and .GOOGLE_CLOUD_PROJECT == "demo-project" and
      .CLOUDSDK_ACTIVE_CONFIG_NAME == null and
      .CLUSTER_NAME == "demo-cluster" and .GKE_LOCATION == "asia-northeast1-a" and
      .INSTANCE_NAME == null and .BACKUP_INSTANCE == null and .DEFAULT_LOCATION == null and
      .MACHINE_TYPE == null and .VERSION == null and .MYSQL_PWD == null)' <<<"$config"
}

@test "SQL clients require connection settings" {
  configure_operations
  run ! --separate-stderr ./compose.sh sql config --quiet
  grep -F 'DEFAULT_LOCATION is required' <<<"$stderr"
}

@test "SQL clients connect to the instance in .env through the proxy" {
  configure_operations
  cat >>.env <<'ENV'
DEFAULT_LOCATION=asia-northeast1
INSTANCE_NAME=demo-instance
MYSQL_PWD=demo-password
ENV
  config=$(./compose.sh sql config --format json)
  jq -e '
    .services as $s |
    .name == "dev-gcp" and
    $s["proxy-sql"].command[-1] == "demo-project:asia-northeast1:demo-instance" and
    ([$s.mysql,$s.schemaspy,$s.adminer] | all(
      .environment.MYSQL_HOST == "proxy-sql" and .environment.MYSQL_PWD == "demo-password"))' <<<"$config"
}
