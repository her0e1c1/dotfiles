#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0
load cli

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  cp run.sh compose*.yaml "$BATS_TEST_TMPDIR/"
  setup_cli
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR/home"
  export GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  mkdir -p "$projects" bin
  export PATH="$PWD/bin:$PATH"
  export COMPOSE_PROJECT_NAME=wrong-project COMPOSE_FILE=missing.yaml
  export GOOGLE_CLOUD_PROJECT=wrong-project CLUSTER_NAME=wrong-cluster LOCATION=wrong-zone
  export INSTANCE_NAME=wrong-instance MYSQL_PWD=wrong-password
  export MYSQL_USER=wrong-user MYSQL_DATABASE=wrong-db
  export BILLING_TABLE=wrong-table
  export CLOUDSDK_CORE_PROJECT=wrong-project CLOUDSDK_ACTIVE_CONFIG_NAME=wrong-config
}

configure_cluster() {
  cat >"$projects/foo-dev.env" <<'ENV'
COMPOSE_PROJECT_NAME=other-project
GOOGLE_CLOUD_PROJECT=demo-project
CLUSTER_NAME=demo-cluster
LOCATION=asia-northeast1-a
ENV
}

configure_sql() {
  configure_cluster
  cat >>"$projects/foo-dev.env" <<'ENV'
INSTANCE_NAME=demo-instance
MYSQL_PWD=demo-password
MYSQL_USER=demo-user
MYSQL_DATABASE=demo-db
BILLING_TABLE=demo-billing.export.gcp_billing_export_resource_v1_X
ENV
}

sql_config() {
  PYTHONPATH=src .venv/bin/python -c '
from gcp_cli.commands.sql import exec_compose
exec_compose("config", "--format", "json")
'
}

@test "the CLI defaults to the gcp project and leaves container names to Compose" {
  unset COMPOSE_PROJECT_NAME
  config=$(docker compose --env-file /dev/null -f compose.yaml config --format json)
  jq -e '.name == "gcp" and .services.gcloud.container_name == null' <<<"$config"
}

@test "the host commands keep the project and configuration that the shell exports" {
  config=$(docker compose --env-file /dev/null -f compose.yaml config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "wrong-project" and .CLOUDSDK_ACTIVE_CONFIG_NAME == "wrong-config"' <<<"$config"
  unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  config=$(docker compose --env-file /dev/null -f compose.yaml config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == null and .CLOUDSDK_ACTIVE_CONFIG_NAME == null' <<<"$config"
}

@test "the host commands stop instead of ignoring KUBECONFIG" {
  printf '#!/bin/sh\necho docker >&2\nexit 99\n' >bin/docker
  chmod +x bin/docker
  KUBECONFIG=$PWD/staging.yaml run -2 --separate-stderr ./run.sh kubectl get pods
  grep -F "KUBECONFIG=$PWD/staging.yaml is set" <<<"$stderr"
}

@test "a target adds its project and script settings to the launcher, without the MySQL password" {
  configure_sql
  config=$(env -u CLOUDSDK_CORE_PROJECT -u GOOGLE_CLOUD_PROJECT -u CLUSTER_NAME -u LOCATION \
    -u INSTANCE_NAME -u BILLING_TABLE docker compose -p gcp --env-file "$projects/foo-dev.env" \
    -f compose.yaml -f compose.target.yaml config --format json)
  jq -e '
    .name == "gcp" and (.services | keys == ["gcloud"]) and
    (.services.gcloud.environment |
      .CLOUDSDK_CORE_PROJECT == "demo-project" and .CLUSTER_NAME == "demo-cluster" and
      .LOCATION == "asia-northeast1-a" and .INSTANCE_NAME == "demo-instance" and
      .BILLING_TABLE == "demo-billing.export.gcp_billing_export_resource_v1_X" and .MYSQL_PWD == null)' <<<"$config"
}

@test "SQL clients require the target location even when the shell exports one" {
  printf '%s\n' GOOGLE_CLOUD_PROJECT=demo-project INSTANCE_NAME=demo-instance >"$projects/foo-dev.env"
  run ! --separate-stderr sql_config
  grep -F 'LOCATION is required' <<<"$stderr"
}

@test "SQL clients use the region of the target zone in the proxy connection name" {
  configure_sql
  config=$(sql_config)
  python3 -c '
import json, sys

config = json.load(sys.stdin)
assert config["name"] == "dev-gcp-foo-dev"
services = config["services"]
assert services["proxy-sql"]["command"][-1] == "demo-project:asia-northeast1:demo-instance"
for client in ("mysql", "mysql8", "schemaspy", "adminer"):
    env = services[client]["environment"]
    assert env["MYSQL_HOST"] == "proxy-sql"
    assert env["MYSQL_PWD"] == "demo-password"
    assert env["MYSQL_USER"] == "demo-user"
    assert env["MYSQL_DATABASE"] == "demo-db"
' <<<"$config"
}

@test "both MySQL clients wait for the Cloud SQL proxy to be healthy" {
  configure_sql
  config=$(sql_config)
  jq -e '
    .services as $s |
    $s["proxy-sql"].healthcheck.test[:3] == ["CMD", "/cloud-sql-proxy", "wait"] and
    ([$s.mysql, $s.mysql8] | all(
      .depends_on["proxy-sql"] | .required and .condition == "service_healthy"))' <<<"$config"
}

@test "only the default MySQL client requests the server public key" {
  configure_sql
  config=$(sql_config)
  jq -e '
    .services as $s |
    $s.mysql.image == "mysql:9.7" and
    $s.mysql.command == ["/workspace/container/mysql.sh", "client", "--get-server-public-key"] and
    $s.mysql8.image == "mysql:8.0" and
    $s.mysql8.command == ["/workspace/container/mysql.sh", "client"]' <<<"$config"
}

@test "an inline target overrides the worktree default and keeps the proxy and network separate" {
  configure_sql
  sed 's/demo-/prod-/g' "$projects/foo-dev.env" >"$projects/foo-prod.env"
  echo 'GOOGLE_CLOUD_PROJECT=local-project' >.env
  dev=$(sql_config)
  prod=$(GCP_TARGET=foo-prod sql_config)
  jq -e --argjson dev "$dev" '
    .networks.default.name != $dev.networks.default.name and
    .services["proxy-sql"].command[-1] == "prod-project:asia-northeast1:prod-instance" and
    .services.mysql.environment.MYSQL_PWD == "prod-password" and
    .services.mysql.environment.OUTPUT_FILE == "upgrade-check.foo-prod.txt" and
    (.services.schemaspy.volumes[0].source | endswith("/.docker/schemaspy/foo-prod")) and
    .name == "dev-gcp-foo-prod"
  ' <<<"$prod"
}

@test "two regions in the same project use separate SQL services" {
  configure_sql
  mv "$projects/foo-dev.env" "$projects/dev.env"
  sed -e 's/asia-northeast1-a/us-central1/' -e 's/demo-instance/batch-instance/' "$projects/dev.env" >"$projects/dev-batch.env"
  dev=$(GCP_TARGET=dev sql_config)
  batch=$(GCP_TARGET=dev-batch sql_config)
  jq -e --argjson dev "$dev" '
    $dev.services["proxy-sql"].command[-1] == "demo-project:asia-northeast1:demo-instance" and
    .services["proxy-sql"].command[-1] == "demo-project:us-central1:batch-instance" and
    $dev.name == "dev-gcp-dev" and .name == "dev-gcp-dev-batch" and
    .networks.default.name != $dev.networks.default.name and
    .services.schemaspy.volumes[0].source != $dev.services.schemaspy.volumes[0].source and
    .services.mysql.environment.OUTPUT_FILE != $dev.services.mysql.environment.OUTPUT_FILE
  ' <<<"$batch"
}

@test "SQL services stop without a project in the target file and say how to set it" {
  configure_sql
  sed -i.bak /^GOOGLE_CLOUD_PROJECT=/d "$projects/foo-dev.env"
  run ! --separate-stderr sql_config
  grep -F 'GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit' <<<"$stderr"
}

@test "SQL services reuse the sign-in volume and leave it alone when they stop" {
  cli=$(docker compose -f compose.yaml config --format json)
  configure_sql
  config=$(sql_config)
  jq -e --argjson cli "$cli" '
    .volumes.gcloud_config.external and .volumes.gcloud_config.name == $cli.volumes.gcloud_config.name
  ' <<<"$config"
}

@test "SQL services reject missing or invalid targets even with a local .env" {
  configure_sql
  cp "$projects/foo-dev.env" .env
  cp "$projects/foo-dev.env" "$HOME/.config/escape.env"
  unset GCP_TARGET
  run -2 --separate-stderr sql_config
  grep -F 'Choose the target to use with gcp use or GCP_TARGET' <<<"$stderr"
  grep -F 'gcp target add' <<<"$stderr"
  GCP_TARGET=../escape run -2 --separate-stderr sql_config
  GCP_TARGET=missing run -2 --separate-stderr sql_config
  grep -F 'gcp target add missing' <<<"$stderr"
}

@test "auth reset refuses to delete either volume while another target is using it" {
  # shellcheck disable=SC2016
  printf '#!/bin/sh\n[ "$1" = ps ] && echo running-proxy || touch attempted-reset\n' >bin/docker
  chmod +x bin/docker
  run -1 --separate-stderr ./cli.sh auth reset
  grep -F 'Credentials are in use' <<<"$stderr"
  test ! -e attempted-reset
}
