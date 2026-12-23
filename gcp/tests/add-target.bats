#!/usr/bin/env bats
# mise and Compose run on the host. The container runs every file without this tag.
# bats file_tags=host

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/.." || return
  mkdir "$BATS_TEST_TMPDIR/checkout"
  cp mise.toml .env.example compose*.yaml target.sh "$BATS_TEST_TMPDIR/checkout/"
  cd -- "$BATS_TEST_TMPDIR/checkout" || return
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
  # The target in use, which add-target must ignore.
  export GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  target_env="$projects/foo-dev.env"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  unset GOOGLE_CLOUD_PROJECT CLOUDSDK_CORE_PROJECT
}

# Loads the files that run.sh loads for a target.
launcher_config() {
  docker compose --env-file "$target_env" -f compose.yaml -f compose.target.yaml config "$@"
}

@test "add-target creates the file of the named target with private permissions" {
  umask 022
  mise run add-target foo-dev
  test -n "$(find "$target_env" -perm 0600 -print)"
  test ! -e .env
}

@test "a new target file sets nothing until the project is uncommented, and then needs nothing else" {
  mise run add-target foo-dev
  run ! --separate-stderr launcher_config --quiet
  grep -F 'GOOGLE_CLOUD_PROJECT is required' <<<"$stderr"
  sed 's/^# GOOGLE_CLOUD_PROJECT=.*/GOOGLE_CLOUD_PROJECT=demo-project/' "$target_env" >edited
  cp edited "$target_env"
  config=$(launcher_config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "demo-project" and
    ([.DEFAULT_LOCATION, .CLUSTER_NAME, .GKE_LOCATION, .INSTANCE_NAME] | all(. == null))' <<<"$config"
}

@test "add-target keeps an existing file and never prints a value" {
  mkdir -p "$projects"
  echo MYSQL_PWD=demo-secret >"$target_env"
  run -1 --separate-stderr mise run add-target foo-dev
  grep -F "$target_env already exists" <<<"$stderr"
  run ! grep -F demo-secret <<<"$output$stderr"
  grep -Fx MYSQL_PWD=demo-secret "$target_env"
}

@test "add-target ignores the target in use" {
  run -0 --separate-stderr mise run add-target foo-prod
  tail -n 1 <<<"$output" | grep -F 'export GCP_TARGET=foo-prod'
  grep -Fx '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id' "$projects/foo-prod.env"
  test ! -e "$target_env"
}

@test "add-target rejects an unsafe name before writing" {
  for invalid in . .. ../escaped foo/bar 'foo dev' Foo-dev; do
    run -2 --separate-stderr mise run add-target "$invalid"
    test -z "$output"
    grep -F 'A target needs a name like foo-dev' <<<"$stderr"
    test ! -e "$HOME/.config"
  done
  test ! -e .env
}
