#!/usr/bin/env bats
# Compose runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Exercise Compose interpolation without reading the user's project files or starting services.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  cp sql.sh run.sh target.sh compose*.yaml mise.toml "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR/home"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR" GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  mkdir -p "$projects" bin
  export PATH="$PWD/bin:$PATH"
  export COMPOSE_PROJECT_NAME=wrong-project COMPOSE_FILE=missing.yaml
  export GOOGLE_CLOUD_PROJECT=wrong-project CLUSTER_NAME=wrong-cluster GKE_LOCATION=wrong-zone
  export INSTANCE_NAME=wrong-instance DEFAULT_LOCATION=wrong-region MYSQL_PWD=wrong-password
  export CLOUDSDK_CORE_PROJECT=wrong-project CLOUDSDK_ACTIVE_CONFIG_NAME=wrong-config
}

# Writes a target file with the project and cluster but no SQL settings.
configure_cluster() {
  cat >"$projects/foo-dev.env" <<'ENV'
COMPOSE_PROJECT_NAME=other-project
GOOGLE_CLOUD_PROJECT=demo-project
CLUSTER_NAME=demo-cluster
GKE_LOCATION=asia-northeast1-a
ENV
}

configure_sql() {
  configure_cluster
  cat >>"$projects/foo-dev.env" <<'ENV'
DEFAULT_LOCATION=asia-northeast1
INSTANCE_NAME=demo-instance
MYSQL_PWD=demo-password
ENV
}

# In Bash 3.2, bats misses a false [[ ]] that is not the last command of a test, so keep it last or
# use a command such as grep or jq.

@test "the host commands keep the project and configuration that the shell exports" {
  # run.sh loads compose.yaml with these options when no target is selected.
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
  printf '#!/bin/sh\necho docker >&2\nexit 99\n' >bin/docker
  chmod +x bin/docker
  KUBECONFIG=$PWD/staging.yaml run -2 --separate-stderr ./run.sh kubectl get pods
  grep -F "KUBECONFIG=$PWD/staging.yaml is set" <<<"$stderr"
}

@test "a target adds its project and script settings to the launcher, without the MySQL password" {
  configure_sql
  # run.sh loads these files with these options for a target, after it unsets the exported settings.
  config=$(env -u CLOUDSDK_CORE_PROJECT -u GOOGLE_CLOUD_PROJECT -u CLUSTER_NAME -u GKE_LOCATION \
    -u INSTANCE_NAME -u DEFAULT_LOCATION docker compose -p dev-gcp --env-file "$projects/foo-dev.env" \
    -f compose.yaml -f compose.target.yaml config --format json)
  jq -e '
    .name == "dev-gcp" and (.services | keys == ["gcloud"]) and
    (.services.gcloud.environment |
      .CLOUDSDK_CORE_PROJECT == "demo-project" and .CLUSTER_NAME == "demo-cluster" and
      .GKE_LOCATION == "asia-northeast1-a" and .INSTANCE_NAME == "demo-instance" and
      .DEFAULT_LOCATION == "asia-northeast1" and .MYSQL_PWD == null)' <<<"$config"
}

@test "SQL clients require connection settings" {
  configure_cluster
  run ! --separate-stderr ./sql.sh config --quiet
  grep -F 'DEFAULT_LOCATION is required' <<<"$stderr"
}

@test "SQL clients connect to the instance in the target file through the proxy" {
  configure_sql
  config=$(./sql.sh config --format json)
  jq -e '
    .services as $s |
    .name == "dev-gcp-foo-dev" and
    $s["proxy-sql"].command[-1] == "demo-project:asia-northeast1:demo-instance" and
    ([$s.mysql,$s.schemaspy,$s.adminer] | all(
      .environment.MYSQL_HOST == "proxy-sql" and .environment.MYSQL_PWD == "demo-password"))' <<<"$config"
}

@test "an inline target overrides the worktree default and keeps the proxy and network separate" {
  configure_sql
  sed 's/demo-/prod-/g' "$projects/foo-dev.env" >"$projects/foo-prod.env"
  # The checkout's old settings must never take part in target selection.
  echo 'GOOGLE_CLOUD_PROJECT=local-project' >.env
  dev=$(./sql.sh config --format json)
  prod=$(GCP_TARGET=foo-prod ./sql.sh config --format json)
  jq -e --argjson dev "$dev" '
    .networks.default.name != $dev.networks.default.name and
    .services["proxy-sql"].command[-1] == "prod-project:asia-northeast1:prod-instance" and
    .services.mysql.environment.MYSQL_PWD == "prod-password" and
    .services.mysql.environment.OUTPUT_FILE == "upgrade-check.foo-prod.txt" and
    (.services.schemaspy.volumes[0].source | endswith("/.docker/schemaspy/foo-prod")) and
    .name == "dev-gcp-foo-prod"
  ' <<<"$prod"
}

@test "two targets with the same project have separate SQL services" {
  configure_sql
  mv "$projects/foo-dev.env" "$projects/dev.env"
  sed 's/demo-instance/batch-instance/' "$projects/dev.env" >"$projects/dev-batch.env"
  dev=$(GCP_TARGET=dev ./sql.sh config --format json)
  batch=$(GCP_TARGET=dev-batch ./sql.sh config --format json)
  jq -e --argjson dev "$dev" '
    $dev.services["proxy-sql"].command[-1] == "demo-project:asia-northeast1:demo-instance" and
    .services["proxy-sql"].command[-1] == "demo-project:asia-northeast1:batch-instance" and
    $dev.name == "dev-gcp-dev" and .name == "dev-gcp-dev-batch" and
    .networks.default.name != $dev.networks.default.name and
    .services.schemaspy.volumes[0].source != $dev.services.schemaspy.volumes[0].source and
    .services.mysql.environment.OUTPUT_FILE != $dev.services.mysql.environment.OUTPUT_FILE
  ' <<<"$batch"
}

@test "SQL services stop without a project in the target file and say how to set it" {
  configure_sql
  sed -i.bak /^GOOGLE_CLOUD_PROJECT=/d "$projects/foo-dev.env"
  run ! --separate-stderr ./sql.sh config --quiet
  grep -F 'GOOGLE_CLOUD_PROJECT is required. Set it with gcp edit-target' <<<"$stderr"
}

@test "the CLI mounts the same credential volumes without reusing the old Compose labels" {
  config=$(docker compose -f compose.yaml config --format json)
  jq -e '
    .volumes as $volumes |
    ($volumes | has("gcloud_config") or has("kube_config") | not) and
    ([.services.gcloud.volumes[] | select(.type == "volume") |
      {key: .target, value: $volumes[.source].name}] | from_entries ==
      {"/config/gcloud": "gcloud_config", "/root/.kube": "kube_config"})
  ' <<<"$config"
}

@test "SQL services reuse the sign-in volume and leave it alone when they stop" {
  cli=$(docker compose -f compose.yaml config --format json)
  configure_sql
  config=$(./sql.sh config --format json)
  jq -e --argjson cli "$cli" '
    .volumes.gcloud_config.external and .volumes.gcloud_config.name == $cli.volumes.gcloud_credentials.name
  ' <<<"$config"
}

@test "SQL services reject missing or invalid targets even with a local .env" {
  configure_sql
  cp "$projects/foo-dev.env" .env
  cp "$projects/foo-dev.env" "$HOME/.config/escape.env"
  unset GCP_TARGET
  run -2 --separate-stderr ./sql.sh config --quiet
  grep -F 'Choose the target to use with gcp_use or GCP_TARGET' <<<"$stderr"
  grep -F 'gcp add-target' <<<"$stderr"
  GCP_TARGET=../escape run -2 --separate-stderr ./sql.sh config --quiet
  GCP_TARGET=missing run -2 --separate-stderr ./sql.sh config --quiet
  grep -F 'gcp add-target missing --project' <<<"$stderr"
}

@test "reset-credentials refuses to delete either volume while another target is using it" {
  # The stub stands in for a running proxy, and the reset can never reach real credentials.
  # shellcheck disable=SC2016
  printf '#!/bin/sh\n[ "$1" = ps ] && echo running-proxy || touch attempted-reset\n' >bin/docker
  chmod +x bin/docker
  run -1 --separate-stderr mise run reset-credentials
  grep -F 'Credentials are in use' <<<"$stderr"
  test ! -e attempted-reset
}
