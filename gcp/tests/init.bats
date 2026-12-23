#!/usr/bin/env bats
# mise and Compose run on the host. The container runs every file without this tag.
# bats file_tags=host

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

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

@test "init creates the selected target file with private permissions" {
  umask 022
  mise run init
  grep -Fx 'GOOGLE_CLOUD_PROJECT=your-gcp-project-id' "$target_env"
  grep -Fx 'MYSQL_PWD=your-mysql-password' "$target_env"
  test -n "$(find "$target_env" -perm 0600 -print)"
  test ! -e .env
}

@test "init keeps the Compose settings for every form of assignment that Compose reads" {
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
  mise run init
  ./compose.sh ops config --format json | diff -u ops-before -
  ./compose.sh sql config --format json | diff -u sql-before -
  test ! -e .env
}

@test "init adds only the missing keys and changes nothing on a second run" {
  mkdir -p "$projects"
  # The last line has no line break.
  printf '%s\n' '# MYSQL_USER=old-user' '#export MYSQL_PWD = old-password' >"$target_env"
  printf 'export GOOGLE_CLOUD_PROJECT=demo-project' >>"$target_env"
  mise run init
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
  mise run init
  cmp "$target_env" first
  test ! -e .env
}

@test "init uses the same selected file from a second checkout and leaves other targets alone" {
  mkdir -p "$projects"
  printf 'GOOGLE_CLOUD_PROJECT=dev-project\n' >"$target_env"
  printf 'GOOGLE_CLOUD_PROJECT=prod-project\n' >"$projects/foo-prod.env"
  cp "$projects/foo-prod.env" prod-before
  mise run init
  cp "$target_env" dev-before
  test ! -e .env
  cd -- "$BATS_TEST_TMPDIR/second-checkout"
  mise run init
  cmp "$target_env" ../checkout/dev-before
  cmp "$projects/foo-prod.env" ../checkout/prod-before
  test ! -e .env
  GCP_TARGET=foo-prod mise run init
  grep -Fx 'GOOGLE_CLOUD_PROJECT=prod-project' "$projects/foo-prod.env"
  grep -Fx 'DEFAULT_LOCATION=asia-northeast1' "$projects/foo-prod.env"
  cmp "$target_env" ../checkout/dev-before
  test ! -e .env
}

@test "init lists the keys that still have example values, without the values" {
  mkdir -p "$projects"
  cat >"$target_env" <<'ENV'
export GOOGLE_CLOUD_PROJECT=your-gcp-project-id
DEFAULT_LOCATION=asia-northeast1
CLUSTER_NAME = "your-gke-cluster-name"
GKE_LOCATION=asia-northeast1
INSTANCE_NAME: your-mysql-instance
# MYSQL_USER=your-mysql-user
MYSQL_PWD=your-mysql-password
MYSQL_DATABASE=demo-your-database
# BACKUP_INSTANCE=your-backup-instance
# MACHINE_TYPE=db-custom-2-7680
# VERSION=MYSQL_8_4
ENV
  cp "$target_env" before
  run -0 --separate-stderr mise run init
  diff -u - <(printf '%s\n' "$output") <<OUT
$target_env
Replace the example values of these keys in $target_env:
  GOOGLE_CLOUD_PROJECT
  CLUSTER_NAME
  INSTANCE_NAME
  MYSQL_PWD
Only SQL tasks and scripts need INSTANCE_NAME and the MYSQL_ keys.
OUT
  # mise reports the task on stderr, which must not show the password either.
  run ! grep -F 'your-mysql-password' <<<"$stderr"
  cmp "$target_env" before
}

@test "init prints only the path when no example values remain" {
  mise run init
  sed 's/=your-.*/=demo-secret/' "$target_env" >edited
  cp edited "$target_env"
  run -0 --separate-stderr mise run init
  [[ $output == "$target_env" ]]
  run ! grep -F 'demo-secret' <<<"$stderr"
  cmp "$target_env" edited
}

@test "init shows the first step when the target is unset, empty or invalid" {
  unset GCP_TARGET
  run -2 --separate-stderr ./target.sh
  [[ -z $output ]]
  grep -F 'Set GCP_TARGET to a name like foo-dev' <<<"$stderr"
  grep -F 'GCP_TARGET=foo-dev mise run init' <<<"$stderr"
  for invalid in '' 'foo dev'; do
    GCP_TARGET="$invalid" run -2 --separate-stderr mise run init </dev/null
    [[ -z $output ]]
    grep -F 'GCP_TARGET=foo-dev mise run init' <<<"$stderr"
  done
}

@test "init rejects absent or unsafe target names before writing" {
  unset GCP_TARGET
  run mise run init </dev/null
  test "$status" -ne 0
  test ! -e "$projects"
  for invalid in '' . .. ../escaped foo/bar 'foo dev'; do
    GCP_TARGET="$invalid" run mise run init </dev/null
    test "$status" -ne 0
    test ! -e "$projects"
  done
  test ! -e .env
  test ! -e "$HOME/.config/escaped.env"
}

@test "init asks for the target name on a terminal and prints how to keep using it" {
  unset GCP_TARGET
  run -0 on_terminal mise run init <<<foo-dev
  grep -F 'Target name (for example foo-dev): ' <<<"$output"
  [[ $output != *'Existing target'* ]]
  tail -n 1 <<<"$output" | grep -F 'To use this target in this shell, run: export GCP_TARGET=foo-dev'
  grep -Fx 'GOOGLE_CLOUD_PROJECT=your-gcp-project-id' "$target_env"
}

@test "init lists the existing targets before it asks" {
  mkdir -p "$projects"
  touch "$projects/bar-dev.env" "$projects/bar-prod.env"
  GCP_TARGET='' run -0 on_terminal mise run init <<<foo-dev
  [[ $output == *'Existing target: bar-dev'*'Existing target: bar-prod'*'Target name'* ]]
  test -s "$target_env"
}

@test "init rejects an invalid or empty answer without asking again or writing" {
  unset GCP_TARGET
  for invalid in '' 'foo dev' ../escaped; do
    run -2 on_terminal mise run init <<<"$invalid"
    [[ $output == *'Target name'*'Set GCP_TARGET to a name like foo-dev'* ]]
    [[ $output != *'Target name'*'Target name'* ]]
    [[ $output != *'export GCP_TARGET'* ]]
    test ! -e "$projects"
  done
}

@test "init does not ask on a terminal when the target is set" {
  run -0 on_terminal mise run init </dev/null
  [[ $output == *"$target_env"* ]]
  [[ $output != *'Target name'* ]]
  [[ $output != *'export GCP_TARGET'* ]]
}

@test "init does not ask without a terminal" {
  unset GCP_TARGET
  run -2 --separate-stderr mise run init <<<foo-dev
  [[ -z $output ]]
  [[ $stderr == *'Set GCP_TARGET to a name like foo-dev'* ]]
  [[ $stderr != *'Target name'* ]]
  test ! -e "$projects"
}
