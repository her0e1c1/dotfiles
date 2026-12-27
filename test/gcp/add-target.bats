#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  mkdir "$BATS_TEST_TMPDIR/checkout"
  cp mise.toml target.example.toml compose*.yaml target.sh target-env.sh "$BATS_TEST_TMPDIR/checkout/"
  cd -- "$BATS_TEST_TMPDIR/checkout" || return
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
  export GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  target_env="$projects/foo-dev.toml"
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  unset GOOGLE_CLOUD_PROJECT CLOUDSDK_CORE_PROJECT
}

launcher_config() {
  ./target-env.sh foo-dev docker compose --env-file /dev/null -f compose.yaml -f compose.target.yaml config "$@"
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
    ([.DEFAULT_LOCATION, .CLUSTER_NAME, .GKE_LOCATION, .INSTANCE_NAME, .BILLING_TABLE] | all(. == null))' <<<"$config"
}

@test "add-target gives one project to several targets, whose names can be short" {
  for name in dev dev-batch 1 a_b; do
    mise run add-target "$name" --project demo-project
    grep -Fx 'project = "demo-project"' "$projects/$name.toml"
  done
}

@test "add-target keeps an existing file and never prints a value" {
  mkdir -p "$projects"
  echo 'mysql_pwd = "demo-secret"' >"$target_env"
  run -1 --separate-stderr mise run add-target foo-dev --project demo-project
  grep -F "$target_env already exists. Edit it with: gcp edit-target foo-dev" <<<"$stderr"
  run ! grep -F demo-secret <<<"$output$stderr"
  grep -Fx 'mysql_pwd = "demo-secret"' "$target_env"
}

@test "add-target ignores the target in use" {
  run -0 --separate-stderr mise run add-target foo-prod --project demo-project
  tail -n 1 <<<"$output" | grep -F 'gcp_use foo-prod'
  test -f "$projects/foo-prod.toml"
  test ! -e "$target_env"
}

@test "add-target sets the project and keeps every other line of target.example.toml" {
  mise run add-target foo-dev --project demo-project
  sed 's/^project = "demo-project"$/# project = "your-gcp-project-id"/' "$target_env" |
    diff -u target.example.toml -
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
  grep -Fx 'project = "a-2345"' "$target_env"
  mise run add-target foo-prod --project a23456789012345678901234567890
  grep -Fx 'project = "a23456789012345678901234567890"' "$projects/foo-prod.toml"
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
