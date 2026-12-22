#!/usr/bin/env bats
# mise and Compose run on the host. The container runs every file without this tag.
# bats file_tags=host

# Run the env task in a copy of gcp/, so it never touches the user's .env.

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  cp mise.toml .env.example compose.sh compose*.yaml "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  # mise runs no task from a config file that is not trusted.
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
}

@test "env keeps the Compose settings for every form of assignment that Compose reads" {
  cat >.env <<'ENV'
export GOOGLE_CLOUD_PROJECT=demo-project
DEFAULT_LOCATION = us-east1
  export INSTANCE_NAME =demo-instance
CLUSTER_NAME: demo-cluster
  GKE_LOCATION=us-east1-b
export MYSQL_USER: demo-user
MYSQL_PWD=demo-password
MYSQL_DATABASE=demo-database
ENV
  ./compose.sh ops config --format json >ops-before
  ./compose.sh sql config --format json >sql-before
  grep -F 'demo-project:us-east1:demo-instance' sql-before
  mise run env
  ./compose.sh ops config --format json | diff -u ops-before -
  ./compose.sh sql config --format json | diff -u sql-before -
}

@test "env adds only the missing keys and changes nothing on a second run" {
  # The last line has no line break.
  printf '%s\n' '# MYSQL_USER=old-user' '#export MYSQL_PWD = old-password' >.env
  printf 'export GOOGLE_CLOUD_PROJECT=demo-project' >>.env
  mise run env
  diff -u - .env <<'ENV'
# MYSQL_USER=old-user
#export MYSQL_PWD = old-password
export GOOGLE_CLOUD_PROJECT=demo-project
DEFAULT_LOCATION=asia-northeast1
CLUSTER_NAME=your-gke-cluster-name
GKE_LOCATION=asia-northeast1
INSTANCE_NAME=your-mysql-instance
MYSQL_DATABASE=your-database-name
# BACKUP_INSTANCE=your-backup-instance
# MACHINE_TYPE=db-custom-2-7680
# VERSION=MYSQL_8_4
ENV
  cp .env first
  mise run env
  cmp .env first
}
