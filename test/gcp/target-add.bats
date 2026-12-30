#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  cp "$BATS_TEST_DIRNAME"/../../gcp/{run.sh,compose*.yaml} .
  export DOCKER_CONFIG="${DOCKER_CONFIG:-$HOME/.docker}"
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir "$HOME"
  export GCP_TARGET=foo-dev
  projects="$HOME/.config/gcp"
  target_env="$projects/foo-dev.env"
  unset GOOGLE_CLOUD_PROJECT LOCATION CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME KUBECONFIG
}

stub_picker() {
  export PATH="$PWD/bin:$PATH"
  mkdir bin
  printf 'alpha-project\tAlpha Team\nbeta-project\tBeta Team\n' >projects
  cat >bin/docker <<'SH'
#!/bin/bash
echo "$*" >>calls
cat projects
if [[ -n ${GCLOUD_EXIT:-} ]]; then
  echo "Project listing failed" >&2
  exit "$GCLOUD_EXIT"
fi
SH
  cat >bin/fzf <<'SH'
#!/bin/bash
[[ " $* " == *' --header-lines=1 '* && " $* " == *' --accept-nth=1 '* ]] || exit 2
cat >table
[[ -n ${CHOICE:-} ]] || exit 130
awk -v id="$CHOICE" 'NR > 1 && $1 == id { print $1 }' table
SH
  chmod +x bin/docker bin/fzf
}

launcher_config() {
  docker compose --env-file "$target_env" -f compose.yaml -f compose.target.yaml config "$@"
}

@test "target add creates the file of the named target with private permissions" {
  umask 022
  run -0 --separate-stderr ./cli.sh target add foo-dev --project demo-project
  grep -Fx "Created $target_env for the project demo-project." <<<"$output"
  test -n "$(find "$target_env" -perm 0600 -print)"
  test ! -e .env
}

@test "target add accepts an inline project before the name and rejects missing or extra arguments" {
  stub_picker
  run -2 ./cli.sh target add foo-dev --project
  run -2 ./cli.sh target add foo-dev --project=demo-project extra
  run -2 ./cli.sh target add foo-dev --all
  run -2 ./cli.sh target add foo-dev --unset
  test ! -e "$target_env"
  run -0 ./cli.sh target add --project=demo-project foo-dev
  grep -Fx GOOGLE_CLOUD_PROJECT=demo-project "$target_env"
  test ! -e calls
}

@test "a new target file has the project and needs nothing else" {
  ./cli.sh target add foo-dev --project demo-project
  config=$(launcher_config --format json)
  jq -e '.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "demo-project" and
    ([.LOCATION, .CLUSTER_NAME, .INSTANCE_NAME, .BILLING_TABLE] | all(. == null))' <<<"$config"
}

@test "target add gives one project to several targets, whose names can be short" {
  for name in dev dev-batch 1 a_b; do
    ./cli.sh target add "$name" --project demo-project
    grep -Fx GOOGLE_CLOUD_PROJECT=demo-project "$projects/$name.env"
  done
}

@test "target add keeps an existing file and never prints a value" {
  mkdir -p "$projects"
  echo MYSQL_PWD=demo-secret >"$target_env"
  run -1 --separate-stderr ./cli.sh target add foo-dev --project demo-project
  grep -F "$target_env already exists. Edit it with: gcp target edit foo-dev" <<<"$stderr"
  run ! grep -F demo-secret <<<"$output$stderr"
  grep -Fx MYSQL_PWD=demo-secret "$target_env"
}

@test "target add ignores the target in use" {
  run -0 --separate-stderr ./cli.sh target add foo-prod --project demo-project
  tail -n 1 <<<"$output" | grep -F 'gcp use foo-prod'
  test -f "$projects/foo-prod.env"
  test ! -e "$target_env"
}

@test "target add sets the project and keeps every other line of .env.example" {
  ./cli.sh target add foo-dev --project demo-project
  sed 's/^GOOGLE_CLOUD_PROJECT=demo-project$/# GOOGLE_CLOUD_PROJECT=your-gcp-project-id/' "$target_env" |
    diff -u .env.example -
}

@test "target add rejects an unsafe name before writing" {
  for invalid in '' . .. ../escaped foo/bar 'foo dev' Foo-dev -dev _dev $'dev\nprod'; do
    run ! --separate-stderr ./cli.sh target add --project demo-project -- "$invalid"
    test -z "$output"
    grep -F 'A target needs a name like dev' <<<"$stderr"
    test ! -e "$HOME/.config"
  done
  test ! -e .env
}

@test "target add accepts project IDs of 6 and 30 characters" {
  ./cli.sh target add foo-dev --project a-2345
  grep -Fx GOOGLE_CLOUD_PROJECT=a-2345 "$target_env"
  ./cli.sh target add foo-prod --project a23456789012345678901234567890
  grep -Fx GOOGLE_CLOUD_PROJECT=a23456789012345678901234567890 "$projects/foo-prod.env"
}

@test "target add rejects an invalid project ID before writing" {
  # shellcheck disable=SC2016
  for invalid in '' a2345 a234567890123456789012345678901 1project my-project- My-project my_project \
    'my project' $'my-project\nMYSQL_PWD=leak' 'my-project;id' '$(id)-project' example.com:my-project; do
    run -2 --separate-stderr ./cli.sh target add foo-dev --project "$invalid"
    test -z "$output"
    grep -F 'A project ID has 6 to 30 lowercase letters' <<<"$stderr"
    test ! -e "$HOME/.config"
  done
}

@test "target add --project prompts for a name and defaults to the project ID" {
  stub_picker
  run -0 --separate-stderr ./cli.sh target add --project demo-project <<<''
  grep -Fx GOOGLE_CLOUD_PROJECT=demo-project "$projects/demo-project.env"
  tail -n 1 <<<"$output" | grep -F 'gcp use demo-project'
  run -0 --separate-stderr ./cli.sh target add --project demo-project <<<batch
  grep -Fx GOOGLE_CLOUD_PROJECT=demo-project "$projects/batch.env"
  test ! -e calls
}

@test "target add NAME offers the projects with their targets and asks for no name" {
  stub_picker
  mkdir -p "$projects"
  cat >"$projects/dev.env" <<'ENV'
GOOGLE_CLOUD_PROJECT=beta-project
export GOOGLE_CLOUD_PROJECT="alpha-project" # active
MYSQL_PWD=demo-secret
touch executed
ENV
  echo "GOOGLE_CLOUD_PROJECT='alpha-project'" >"$projects/dev-batch.env"
  echo GOOGLE_CLOUD_PROJECT=hidden-project >"$projects/hidden.env"
  GCP_TARGET=missing CHOICE=beta-project run -0 --separate-stderr ./cli.sh target add foo-prod </dev/null
  diff -u - table <<'EOF'
PROJECT_ID     NAME        TARGETS
alpha-project  Alpha Team  dev, dev-batch
beta-project   Beta Team   -
EOF
  grep -Fx GOOGLE_CLOUD_PROJECT=beta-project "$projects/foo-prod.env"
  tail -n 1 <<<"$output" | grep -F 'gcp use foo-prod'
  test "$(wc -l <calls)" -eq 1
  grep -F -- '--env-file /dev/null' calls
  grep -F 'gcloud projects list' calls
  [[ $stderr != *'No target is selected'* ]]
  [[ $output$stderr != *demo-secret* ]]
  test ! -e executed
}

@test "target add picks the project, then defaults the name to its ID" {
  stub_picker
  CHOICE=beta-project run -0 --separate-stderr ./cli.sh target add <<<''
  grep -Fx GOOGLE_CLOUD_PROJECT=beta-project "$projects/beta-project.env"
  tail -n 1 <<<"$output" | grep -F 'gcp use beta-project'
  test ! -e "$projects/alpha-project.env"
}

@test "target add never overwrites a name given at the prompt" {
  stub_picker
  mkdir -p "$projects"
  echo GOOGLE_CLOUD_PROJECT=alpha-project >"$projects/dev.env"
  CHOICE=beta-project run -1 --separate-stderr ./cli.sh target add <<<dev
  grep -F 'already exists' <<<"$stderr"
  diff -u - "$projects/dev.env" <<<GOOGLE_CLOUD_PROJECT=alpha-project
}

@test "target add stops before the project listing when the name is taken or invalid" {
  stub_picker
  mkdir -p "$projects"
  touch "$target_env"
  export CHOICE=alpha-project
  run -1 --separate-stderr ./cli.sh target add foo-dev
  grep -F 'already exists' <<<"$stderr"
  for invalid in '' ../escape; do
    run -2 --separate-stderr ./cli.sh target add "$invalid"
    grep -F 'A target needs a name' <<<"$stderr"
  done
  test ! -e calls
}

@test "target add writes nothing on cancellation, EOF or an invalid name" {
  stub_picker
  run -130 ./cli.sh target add <<<''
  export CHOICE=alpha-project
  run -1 ./cli.sh target add </dev/null
  run -2 ./cli.sh target add <<<../escape
  grep -F 'A target needs a name' <<<"$output"
  test ! -e "$HOME/.config"
}

@test "target add treats an empty --project as an invalid ID and not as a request for the picker" {
  stub_picker
  CHOICE=alpha-project run -2 --separate-stderr ./cli.sh target add --project '' <<<dev
  grep -F 'A project ID has 6 to 30 lowercase letters' <<<"$stderr"
  test ! -e calls
  test ! -e "$HOME/.config"
}

@test "target add fails without a picker when the account has no projects" {
  stub_picker
  : >projects
  run -1 --separate-stderr ./cli.sh target add foo-dev
  grep -F 'No projects found' <<<"$stderr"
  test ! -e table
  test ! -e "$HOME/.config"
}

@test "a failed project listing never offers partial results or creates a target" {
  stub_picker
  GCLOUD_EXIT=3 CHOICE=alpha-project run -3 --separate-stderr ./cli.sh target add <<<dev
  grep -F 'Project listing failed' <<<"$stderr"
  test ! -e table
  test ! -e "$HOME/.config"
}
