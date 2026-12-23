#!/usr/bin/env bats
# Compose runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Exercise Compose interpolation without reading the user's project files or starting services.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  cp -R compose.sh target.sh compose*.yaml mise.toml mise-tasks "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}" HOME="$BATS_TEST_TMPDIR/home"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR" GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  mkdir -p "$projects" bin
  export PATH="$PWD/bin:$PATH"
  export COMPOSE_PROJECT_NAME=wrong-project COMPOSE_FILE=missing.yaml
  export GOOGLE_CLOUD_PROJECT=wrong-project CLUSTER_NAME=wrong-cluster GKE_LOCATION=wrong-zone
  export INSTANCE_NAME=wrong-instance DEFAULT_LOCATION=wrong-region MYSQL_PWD=wrong-password
  export BACKUP_INSTANCE=wrong-source VERSION=wrong-version MACHINE_TYPE=wrong-tier
  export CLOUDSDK_CORE_PROJECT=wrong-project CLOUDSDK_ACTIVE_CONFIG_NAME=wrong-config
}

# Writes a target file with the project and cluster but no SQL settings.
configure_operations() {
  cat >"$projects/foo-dev.env" <<'ENV'
COMPOSE_PROJECT_NAME=other-project
GOOGLE_CLOUD_PROJECT=demo-project
CLUSTER_NAME=demo-cluster
GKE_LOCATION=asia-northeast1-a
ENV
}

configure_sql() {
  configure_operations
  cat >>"$projects/foo-dev.env" <<'ENV'
DEFAULT_LOCATION=asia-northeast1
INSTANCE_NAME=demo-instance
MYSQL_PWD=demo-password
ENV
}

# In Bash 3.2, bats misses a false [[ ]] that is not the last command of a test, so keep it last or
# use a command such as grep or jq.

@test "the CLI needs no target and loads only the gcloud service" {
  unset GCP_TARGET
  services=$(./compose.sh cli config --services)
  [[ $services == gcloud ]]
}

@test "sign-in ignores the exported project and configuration" {
  config=$(./compose.sh cli config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == null and .CLOUDSDK_ACTIVE_CONFIG_NAME == null and
    .KUBECONFIG == "/no-target-selected"' <<<"$config"
}

@test "the host commands keep the project and configuration that the shell exports" {
  unset GCP_TARGET
  config=$(./compose.sh host config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "wrong-project" and .CLOUDSDK_ACTIVE_CONFIG_NAME == "wrong-config"' <<<"$config"
  unset CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  config=$(./compose.sh host config --format json)
  # Compose leaves a key without a value unset in the container.
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == null and .CLOUDSDK_ACTIVE_CONFIG_NAME == null' <<<"$config"
}

@test "a host command gets the target project without the operations workspace or SQL secrets" {
  configure_sql
  unset CLOUDSDK_CORE_PROJECT
  config=$(./compose.sh host config --format json)
  jq -e '
    .name == "dev-gcp" and (.services | keys == ["gcloud"]) and
    (.services.gcloud.volumes | all(.target != "/workspace")) and
    (.services.gcloud.environment |
      .CLOUDSDK_CORE_PROJECT == "demo-project" and .KUBECONFIG == "/root/.kube/targets/foo-dev" and
      .CLUSTER_NAME == null and .MYSQL_PWD == null)' <<<"$config"
}

@test "operations use the selected project and cluster over exported values and need no SQL settings" {
  configure_operations
  config=$(./compose.sh ops config --format json)
  jq -e '
    .name == "dev-gcp-foo-dev" and (.services | keys == ["gcloud"]) and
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

@test "SQL clients connect to the instance in the target file through the proxy" {
  configure_sql
  config=$(./compose.sh sql config --format json)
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
  dev=$(./compose.sh sql config --format json)
  prod=$(GCP_TARGET=foo-prod ./compose.sh sql config --format json)
  jq -e --argjson dev "$dev" '
    .networks.default.name != $dev.networks.default.name and
    .services["proxy-sql"].command[-1] == "prod-project:asia-northeast1:prod-instance" and
    .services.mysql.environment.MYSQL_PWD == "prod-password" and
    .services.mysql.environment.OUTPUT_FILE == "upgrade-check.foo-prod.txt" and
    (.services.schemaspy.volumes[0].source | endswith("/.docker/schemaspy/foo-prod")) and
    .name == "dev-gcp-foo-prod"
  ' <<<"$prod"
  config=$(./compose.sh ops config --format json)
  jq -e '.services.gcloud.environment.CLOUDSDK_CORE_PROJECT == "demo-project"' <<<"$config"
}

@test "target containers reuse the CLI credentials" {
  cli=$(./compose.sh cli config --format json)
  configure_sql
  config=$(./compose.sh sql config --format json)
  jq -e --argjson cli "$cli" '
    .volumes as $v |
    (["gcloud_config","kube_config"] | all(
      $v[.].external and $v[.].name == $cli.volumes[.].name))
  ' <<<"$config"
}

@test "operations reject missing or invalid targets even with a local .env" {
  configure_sql
  cp "$projects/foo-dev.env" .env
  cp "$projects/foo-dev.env" "$HOME/.config/escape.env"
  unset GCP_TARGET
  for mode in ops sql; do
    run -2 --separate-stderr ./compose.sh "$mode" config --quiet
    grep -F 'Choose the target to use with gcloud_projects or GCP_TARGET' <<<"$stderr"
    grep -F 'mise run add-target' <<<"$stderr"
    GCP_TARGET=../escape run -2 --separate-stderr ./compose.sh "$mode" config --quiet
    GCP_TARGET=missing run -2 --separate-stderr ./compose.sh "$mode" config --quiet
    grep -F 'mise run add-target missing' <<<"$stderr"
  done
}

@test "down only needs the target name and pull needs no target at all" {
  # A network with the labels of a target that has no file stands in for its services.
  project=dev-gcp-bats-down-$$
  docker network create --label "com.docker.compose.project=$project" \
    --label com.docker.compose.network=default "${project}_default"
  GCP_TARGET=bats-down-$$ run -0 ./compose.sh sql down
  run ! docker network inspect "${project}_default"
  unset GCP_TARGET
  run -2 ./compose.sh sql down
  run -0 ./compose.sh sql pull --dry-run
  grep -F cloud-sql-proxy <<<"$output"
}

@test "reset-credentials refuses to delete either volume while another target is using it" {
  # Even if mise changes PATH, the reset can never reach real credentials.
  printf '#!/bin/sh\ntouch attempted-reset\n' >compose.sh
  printf '#!/bin/sh\necho running-proxy\n' >bin/docker
  chmod +x bin/docker
  run -1 --separate-stderr mise run reset-credentials
  grep -F 'Credentials are in use' <<<"$stderr"
  test ! -e attempted-reset
}

@test "mysql-table saves each target's schema separately" {
  printf '#!/bin/sh\nprintenv GCP_TARGET\n' >bin/docker
  chmod +x bin/docker
  configure_sql
  cp "$projects/foo-dev.env" "$projects/foo-prod.env"
  mise run mysql-table
  GCP_TARGET=foo-prod mise run mysql-table
  grep -Fx foo-dev table.foo-dev.sql
  grep -Fx foo-prod table.foo-prod.sql
}

@test "mysql-table names a missing setting and keeps the previous schema" {
  # Run the container's command on the host with the target file, as Compose would.
  cat >bin/docker <<'EOF'
#!/bin/bash
set -a
. "$HOME/.config/gcp/$GCP_TARGET.env"
while [[ $1 != sh ]]; do shift; done
MYSQL_HOST=proxy-sql MYSQL_PORT=3306 exec "$@"
EOF
  printf '#!/bin/sh\necho schema\n' >bin/mysqldump
  chmod +x bin/docker bin/mysqldump
  configure_sql
  printf '%s\n' MYSQL_USER=demo-user MYSQL_DATABASE=demo-database >>"$projects/foo-dev.env"
  cp "$projects/foo-dev.env" complete
  mise run mysql-table
  grep -Fx schema table.foo-dev.sql
  echo previous >table.foo-dev.sql
  for key in MYSQL_USER MYSQL_PWD MYSQL_DATABASE; do
    grep -v "^$key=" complete >"$projects/foo-dev.env"
    run ! --separate-stderr mise run mysql-table
    grep -F "$key is required" <<<"$stderr"
    grep -Fx previous table.foo-dev.sql
  done
}

@test "GKE tasks run their script from the workspace root and forward dry-run only on request" {
  # Record the arguments instead of contacting a cluster.
  cat >compose.sh <<'SH'
#!/bin/sh
echo "$*"
SH
  mkdir subdir
  cd subdir || return
  run -0 --separate-stderr mise run gke-network --dry-run
  prefix="ops run --rm -q gcloud bash scripts/gke"
  grep -Fx "$prefix/authorize-network.sh --dry-run" <<<"$output"
  run -0 --separate-stderr mise run gke-network
  grep -Fx "$prefix/authorize-network.sh" <<<"$output"
  run -0 --separate-stderr mise run gke
  grep -Fx "$prefix/auth.sh" <<<"$output"
  run -0 --separate-stderr mise run k9s
  grep -Fx "$prefix/k9s.sh" <<<"$output"
}

@test "sh and mysqlsh preserve argument boundaries and sh runs in the caller's subdirectory" {
  cat >compose.sh <<'SH'
#!/bin/sh
printf '<%s>\n' "$@"
SH
  mkdir "sub dir"
  cd "sub dir" || return
  run -0 --separate-stderr mise run bash
  grep -Fx "</workspace/sub dir>" <<<"$output"
  run ! --separate-stderr mise run sh
  grep -F '<script>' <<<"$stderr"
  args=("a b" "it's" '' "\$HOME" '--flag=value')
  run -0 --separate-stderr mise run sh "my script.sh" -- "${args[@]}"
  diff -u <(printf '<%s>\n' ops run --rm -q -w '/workspace/sub dir' gcloud bash -- 'my script.sh' "${args[@]}") <(echo "$output")
  run -0 --separate-stderr mise run mysqlsh -- "${args[@]}"
  diff -u <(printf '<%s>\n' sql run --rm -q mysql bash scripts/mysql/check-for-server-upgrade.sh "${args[@]}") <(echo "$output")
}
