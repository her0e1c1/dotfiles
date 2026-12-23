#!/usr/bin/env bats
# mise and Compose run on the host. The container runs every file without this tag.
# bats file_tags=host

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  mkdir "$BATS_TEST_TMPDIR/checkout" "$BATS_TEST_TMPDIR/second-checkout"
  cp -R mise.toml mise-tasks .env.example compose.sh compose*.yaml target.sh "$BATS_TEST_TMPDIR/checkout/"
  cp -R "$BATS_TEST_TMPDIR/checkout/." "$BATS_TEST_TMPDIR/second-checkout/"
  cd -- "$BATS_TEST_TMPDIR/checkout" || return
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
  # The target in use, which add-target must ignore.
  export GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  target_env="$projects/foo-dev.env"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
}

# Runs a command on a new terminal and types the standard input of this function into it.
# The arguments of `script` differ between macOS and Linux, but both have this Python. A python3
# found through PATH can be a mise shim, which needs the real HOME.
# The alarm closes the terminal if the command waits for more input.
on_terminal() {
  /usr/bin/python3 -c '
import os, pty, signal, sys
def read(fd):
    data = os.read(fd, 1024)
    # When the command ends, Linux raises this error itself. macOS returns no data, and
    # pty.spawn in its Python 3.9 would wait forever.
    if not data:
        raise OSError
    return data
signal.alarm(30)
sys.exit(os.waitstatus_to_exitcode(pty.spawn(sys.argv[1:], read)))
' "$@"
}

@test "add-target creates the file of the named target with private permissions" {
  umask 022
  mise run add-target foo-dev
  test -n "$(find "$target_env" -perm 0600 -print)"
  test ! -e .env
}

@test "a new target file sets nothing until the project is uncommented, and then needs nothing else" {
  mise run add-target foo-dev
  run ! --separate-stderr ./compose.sh ops config --quiet
  grep -F 'GOOGLE_CLOUD_PROJECT is required' <<<"$stderr"
  sed 's/^# GOOGLE_CLOUD_PROJECT=.*/GOOGLE_CLOUD_PROJECT=demo-project/' "$target_env" >edited
  cp edited "$target_env"
  config=$(./compose.sh ops config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "demo-project" and
    ([.DEFAULT_LOCATION, .CLUSTER_NAME, .GKE_LOCATION, .INSTANCE_NAME, .BACKUP_INSTANCE, .MACHINE_TYPE, .VERSION] |
      all(. == null))' <<<"$config"
}

@test "add-target keeps the Compose settings for every form of assignment that Compose reads" {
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
  mise run add-target foo-dev
  ./compose.sh ops config --format json | diff -u ops-before -
  ./compose.sh sql config --format json | diff -u sql-before -
  test ! -e .env
}

@test "add-target adds only the missing keys and changes nothing on a second run" {
  mkdir -p "$projects"
  # The last line has no line break.
  printf '%s\n' '# MYSQL_USER=old-user' '#export MYSQL_PWD = old-password' >"$target_env"
  printf 'export GOOGLE_CLOUD_PROJECT=demo-project' >>"$target_env"
  mise run add-target foo-dev
  diff -u - "$target_env" <<'ENV'
# MYSQL_USER=old-user
#export MYSQL_PWD = old-password
export GOOGLE_CLOUD_PROJECT=demo-project
# DEFAULT_LOCATION=asia-northeast1
# CLUSTER_NAME=your-gke-cluster-name
# GKE_LOCATION=asia-northeast1
# INSTANCE_NAME=your-mysql-instance
# MYSQL_DATABASE=your-database-name
# BACKUP_INSTANCE=your-backup-instance
# MACHINE_TYPE=db-custom-2-7680
# VERSION=MYSQL_8_4
ENV
  cp "$target_env" first
  mise run add-target foo-dev
  cmp "$target_env" first
  test ! -e .env
}

@test "add-target uses the same file from a second checkout and leaves other targets alone" {
  mkdir -p "$projects"
  printf 'GOOGLE_CLOUD_PROJECT=dev-project\n' >"$target_env"
  printf 'GOOGLE_CLOUD_PROJECT=prod-project\n' >"$projects/foo-prod.env"
  cp "$projects/foo-prod.env" prod-before
  mise run add-target foo-dev
  cp "$target_env" dev-before
  test ! -e .env
  cd -- "$BATS_TEST_TMPDIR/second-checkout"
  mise run add-target foo-dev
  cmp "$target_env" ../checkout/dev-before
  cmp "$projects/foo-prod.env" ../checkout/prod-before
  test ! -e .env
  mise run add-target foo-prod
  grep -Fx 'GOOGLE_CLOUD_PROJECT=prod-project' "$projects/foo-prod.env"
  grep -Fx '# DEFAULT_LOCATION=asia-northeast1' "$projects/foo-prod.env"
  cmp "$target_env" ../checkout/dev-before
  test ! -e .env
}

@test "add-target asks for the project while the file does not set it, and never prints a value" {
  mkdir -p "$projects"
  for line in '# GOOGLE_CLOUD_PROJECT=demo' 'GOOGLE_CLOUD_PROJECT=' 'export GOOGLE_CLOUD_PROJECT = ""' "GOOGLE_CLOUD_PROJECT: ''"; do
    printf '%s\n' "$line" MYSQL_PWD=demo-secret >"$target_env"
    run -0 --separate-stderr mise run add-target foo-dev
    grep -F "Uncomment GOOGLE_CLOUD_PROJECT and set it in $target_env" <<<"$output"
    # mise reports the task on stderr, which must not show the password either.
    run ! grep -F demo-secret <<<"$output$stderr"
  done
}

@test "add-target prints only the path and the export command when the project is set" {
  mise run add-target foo-dev
  cp "$target_env" new
  for line in GOOGLE_CLOUD_PROJECT=demo 'export GOOGLE_CLOUD_PROJECT=demo' 'GOOGLE_CLOUD_PROJECT = "demo"' "GOOGLE_CLOUD_PROJECT: 'demo'"; do
    { cat new && echo "$line"; } >"$target_env"
    run -0 --separate-stderr mise run add-target foo-dev
    diff -u - <(printf '%s\n' "$output") <<OUT
$target_env
To use this target in this shell, run gcloud_projects or: export GCP_TARGET=foo-dev
OUT
  done
}

@test "add-target ignores the target in use" {
  run -0 --separate-stderr mise run add-target foo-prod
  tail -n 1 <<<"$output" | grep -F 'export GCP_TARGET=foo-prod'
  grep -Fx '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id' "$projects/foo-prod.env"
  test ! -e "$target_env"
}

@test "add-target rejects an unsafe name before writing" {
  for invalid in '' . .. ../escaped foo/bar 'foo dev' Foo-dev; do
    run -2 --separate-stderr mise run add-target "$invalid" </dev/null
    test -z "$output"
    grep -F 'A target needs a name like foo-dev' <<<"$stderr"
    test ! -e "$HOME/.config"
  done
  test ! -e .env
}

@test "add-target without a name fails instead of asking when there is no terminal" {
  run -2 --separate-stderr mise run add-target <<<foo-prod
  test -z "$output"
  grep -F 'mise run add-target' <<<"$stderr"
  test ! -e "$projects"
  [[ $stderr != *'Target name'* ]]
}

@test "add-target without a name asks on a terminal even when a target is in use" {
  run -0 on_terminal mise run add-target <<<foo-prod
  grep -F 'Target name (for example foo-dev): ' <<<"$output"
  tail -n 1 <<<"$output" | grep -F 'To use this target in this shell, run gcloud_projects or: export GCP_TARGET=foo-prod'
  grep -Fx '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id' "$projects/foo-prod.env"
  test ! -e "$target_env"
  [[ $output != *'Existing target'* ]]
}

@test "add-target lists the existing targets before it asks" {
  mkdir -p "$projects"
  touch "$projects/bar-dev.env" "$projects/bar-prod.env"
  run -0 on_terminal mise run add-target <<<foo-prod
  test -s "$projects/foo-prod.env"
  [[ $output == *'Existing target: bar-dev'*'Existing target: bar-prod'*'Target name'* ]]
}

@test "add-target rejects an invalid or empty answer without asking again or writing" {
  for invalid in '' 'foo dev' ../escaped; do
    run -2 on_terminal mise run add-target <<<"$invalid"
    grep -F 'A target needs a name like foo-dev' <<<"$output"
    test "$(grep -o 'Target name' <<<"$output" | wc -l)" -eq 1
    test ! -e "$HOME/.config"
  done
}
