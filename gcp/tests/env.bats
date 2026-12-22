#!/usr/bin/env bats
# mise and Compose run on the host. The container runs every file without this tag.
# bats file_tags=host

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  mkdir "$BATS_TEST_TMPDIR/checkout" "$BATS_TEST_TMPDIR/second-checkout"
  cp mise.toml .env.example compose.sh compose*.yaml target.sh "$BATS_TEST_TMPDIR/checkout/"
  cp -R "$BATS_TEST_TMPDIR/checkout/." "$BATS_TEST_TMPDIR/second-checkout/"
  cd -- "$BATS_TEST_TMPDIR/checkout" || return
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
  export GCP_TARGET=foo-dev
  projects="$HOME/dotfiles/gcp/projects"
  target_env="$projects/foo-dev.env"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
}

@test "env creates the selected target file with private permissions" {
  umask 022
  mise run env
  grep -Fx 'GOOGLE_CLOUD_PROJECT=your-gcp-project-id' "$target_env"
  grep -Fx 'MYSQL_PWD=your-mysql-password' "$target_env"
  test -n "$(find "$target_env" -perm 0600 -print)"
  test ! -e .env
}

@test "env keeps the Compose settings for every form of assignment that Compose reads" {
  mkdir -p "$projects"
  cat >"$target_env" <<'ENV'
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
  test ! -e .env
}

@test "env adds only the missing keys and changes nothing on a second run" {
  mkdir -p "$projects"
  # The last line has no line break.
  printf '%s\n' '# MYSQL_USER=old-user' '#export MYSQL_PWD = old-password' >"$target_env"
  printf 'export GOOGLE_CLOUD_PROJECT=demo-project' >>"$target_env"
  mise run env
  diff -u - "$target_env" <<'ENV'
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
  cp "$target_env" first
  mise run env
  cmp "$target_env" first
  test ! -e .env
}

@test "env uses the same selected file from a second checkout and leaves other targets alone" {
  mkdir -p "$projects"
  printf 'GOOGLE_CLOUD_PROJECT=dev-project\n' >"$target_env"
  printf 'GOOGLE_CLOUD_PROJECT=prod-project\n' >"$projects/foo-prod.env"
  cp "$projects/foo-prod.env" prod-before
  mise run env
  cp "$target_env" dev-before
  test ! -e .env
  cd -- "$BATS_TEST_TMPDIR/second-checkout"
  mise run env
  cmp "$target_env" ../checkout/dev-before
  cmp "$projects/foo-prod.env" ../checkout/prod-before
  test ! -e .env
  GCP_TARGET=foo-prod mise run env
  grep -Fx 'GOOGLE_CLOUD_PROJECT=prod-project' "$projects/foo-prod.env"
  grep -Fx 'DEFAULT_LOCATION=asia-northeast1' "$projects/foo-prod.env"
  cmp "$target_env" ../checkout/dev-before
  test ! -e .env
}

@test "env rejects absent or unsafe target names before writing" {
  unset GCP_TARGET
  run mise run env
  test "$status" -ne 0
  test ! -e "$projects"
  for invalid in '' . .. ../escaped foo/bar 'foo dev'; do
    GCP_TARGET="$invalid" run mise run env
    test "$status" -ne 0
    test ! -e "$projects"
  done
  test ! -e .env
  test ! -e "$HOME/dotfiles/gcp/escaped.env"
}
