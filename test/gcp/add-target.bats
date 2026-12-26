#!/usr/bin/env bats
# mise and Compose run on the host. The container runs every file without this tag.
# bats file_tags=host

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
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
  run -0 --separate-stderr mise run add-target foo-dev --project demo-project
  grep -Fx "Created $target_env for the project demo-project." <<<"$output"
  test -n "$(find "$target_env" -perm 0600 -print)"
  test ! -e .env
}

@test "a new target file has the project and needs nothing else" {
  mise run add-target foo-dev --project demo-project
  config=$(launcher_config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "demo-project" and
    ([.DEFAULT_LOCATION, .CLUSTER_NAME, .GKE_LOCATION, .INSTANCE_NAME] | all(. == null))' <<<"$config"
}

@test "add-target gives one project to several targets, whose names can be short" {
  for name in dev dev-batch 1 a_b; do
    mise run add-target "$name" --project demo-project
    grep -Fx GOOGLE_CLOUD_PROJECT=demo-project "$projects/$name.env"
  done
}

@test "add-target keeps an existing file and never prints a value" {
  mkdir -p "$projects"
  echo MYSQL_PWD=demo-secret >"$target_env"
  run -1 --separate-stderr mise run add-target foo-dev --project demo-project
  grep -F "$target_env already exists. Edit it with: gcp edit-target foo-dev" <<<"$stderr"
  run ! grep -F demo-secret <<<"$output$stderr"
  grep -Fx MYSQL_PWD=demo-secret "$target_env"
}

@test "add-target ignores the target in use" {
  run -0 --separate-stderr mise run add-target foo-prod --project demo-project --env prod
  tail -n 1 <<<"$output" | grep -F 'gcp_use foo-prod'
  test -f "$projects/foo-prod.env"
  test ! -e "$target_env"
}

@test "add-target sets the project and each environment and keeps every other line of .env.example" {
  for environment in dev stg staging pro prd prod production; do
    mise run add-target "foo-$environment" --project demo-project --env "$environment"
    diff -u <(sed -e 's/^# GOOGLE_CLOUD_PROJECT=your-gcp-project-id$/GOOGLE_CLOUD_PROJECT=demo-project/' \
      -e "s/^# ENVIRONMENT=dev$/ENVIRONMENT=$environment/" .env.example) "$projects/foo-$environment.env"
    grep -Fx GOOGLE_CLOUD_PROJECT=demo-project "$projects/foo-$environment.env"
    grep -Fx "ENVIRONMENT=$environment" "$projects/foo-$environment.env"
  done
}

@test "add-target without --env leaves the environment unset" {
  mise run add-target foo-dev --project demo-project
  sed 's/^GOOGLE_CLOUD_PROJECT=demo-project$/# GOOGLE_CLOUD_PROJECT=your-gcp-project-id/' "$target_env" |
    diff -u .env.example -
}

@test "add-target rejects an unknown environment before writing" {
  for invalid in '' product PROD 'dev prod' $'dev\nMYSQL_PWD=leak'; do
    run ! --separate-stderr mise run add-target foo-dev --project demo-project --env "$invalid"
  done
  test ! -e "$HOME/.config"
}

@test "add-target rejects an unsafe name before writing" {
  for invalid in '' . .. ../escaped foo/bar 'foo dev' Foo-dev -dev _dev $'dev\nprod'; do
    run ! --separate-stderr mise run add-target --project demo-project -- "$invalid"
    test -z "$output"
    grep -F 'A target needs a name like dev' <<<"$stderr"
    test ! -e "$HOME/.config"
  done
  test ! -e .env
}

@test "add-target requires a project before writing" {
  run ! --separate-stderr mise run add-target foo-dev
  grep -F -- --project <<<"$stderr"
  test ! -e "$HOME/.config"
}

@test "add-target accepts project IDs of 6 and 30 characters" {
  mise run add-target foo-dev --project a-2345
  grep -Fx GOOGLE_CLOUD_PROJECT=a-2345 "$target_env"
  mise run add-target foo-prod --project a23456789012345678901234567890
  grep -Fx GOOGLE_CLOUD_PROJECT=a23456789012345678901234567890 "$projects/foo-prod.env"
}

@test "add-target rejects an invalid project ID before writing" {
  # shellcheck disable=SC2016
  for invalid in '' a2345 a234567890123456789012345678901 1project my-project- My-project my_project \
    'my project' $'my-project\nMYSQL_PWD=leak' 'my-project;id' '$(id)-project' example.com:my-project; do
    run -2 --separate-stderr mise run add-target foo-dev --project "$invalid"
    test -z "$output"
    grep -F 'A project ID has 6 to 30 lowercase letters' <<<"$stderr"
    test ! -e "$HOME/.config"
  done
}
