#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_DIRNAME/../../gcp" || return
  cp mise.toml run.sh target.sh .env.example projects.sh target-value.sh "$BATS_TEST_TMPDIR/"
  cd "$BATS_TEST_TMPDIR" || return
  export HOME="$PWD/home" MISE_TRUSTED_CONFIG_PATHS="$PWD" PATH="$PWD/bin:$PATH"
  unset GCP_TARGET KUBECONFIG CLOUDSDK_CORE_PROJECT CLOUDSDK_ACTIVE_CONFIG_NAME
  targets="$HOME/.config/gcp"
  mkdir "$HOME" bin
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
read -r id name targets
[[ "$id $name $targets" == 'PROJECT_ID NAME TARGETS' ]] || exit 2
cat >choices
[[ -n ${CHOICE:-} ]] || exit 130
awk -v id="$CHOICE" '$1 == id {print $1}' choices
SH
  chmod +x bin/docker bin/fzf
}

@test "projects lists the active account's projects without selecting or creating a target" {
  run -0 --separate-stderr mise run projects
  grep -F -- '--env-file /dev/null' calls
  grep -F 'gcloud projects list' calls
  grep -F -- '--sort-by=projectId' calls
  grep -F -- '--format=value(projectId,name)' calls
  [[ $stderr != *'No target is selected'* ]]
  diff -u - <(awk '{$1=$1; print}' <<<"$output") <<'EOF'
PROJECT_ID NAME TARGETS
alpha-project Alpha Team -
beta-project Beta Team -
EOF
  test ! -e choices
  test ! -e "$targets"
}

@test "projects ignores a stale selection and shows all matching targets without running their files or printing secrets" {
  mkdir -p "$targets"
  cat >"$targets/dev.env" <<'ENV'
GOOGLE_CLOUD_PROJECT=beta-project
export GOOGLE_CLOUD_PROJECT="alpha-project" # active
MYSQL_PWD=demo-secret
touch executed
ENV
  echo "GOOGLE_CLOUD_PROJECT='alpha-project'" >"$targets/dev-batch.env"
  echo GOOGLE_CLOUD_PROJECT=hidden-project >"$targets/hidden.env"
  GCP_TARGET=missing run -0 --separate-stderr mise run projects
  [[ $stderr != *'No target is selected'* ]]
  [[ $output$stderr != *demo-secret* ]]
  [[ $output != *hidden* ]]
  grep -E '^alpha-project +Alpha Team +dev, dev-batch$' <<<"$output"
  grep -E '^beta-project +Beta Team +-$' <<<"$output"
  test ! -e executed
}

@test "projects --add-target offers the table once and defaults the new name to the selected project ID" {
  CHOICE=beta-project run -0 --separate-stderr mise run projects --add-target <<<''
  test "$(wc -l <calls)" -eq 1
  diff -u - <(awk '{$1=$1; print}' choices) <<'EOF'
alpha-project Alpha Team -
beta-project Beta Team -
EOF
  grep -Fx GOOGLE_CLOUD_PROJECT=beta-project "$targets/beta-project.env"
  grep -F 'gcp_use beta-project' <<<"$output"
  test ! -e "$targets/alpha-project.env"
}

@test "projects --add-target accepts another target for the same project and never overwrites an existing name" {
  mkdir -p "$targets"
  echo GOOGLE_CLOUD_PROJECT=alpha-project >"$targets/dev.env"
  GCP_TARGET=dev CHOICE=alpha-project run -0 mise run projects --add-target <<<batch
  grep -F -- '--env-file /dev/null' calls
  grep -E '^alpha-project +Alpha Team +dev$' choices
  grep -Fx GOOGLE_CLOUD_PROJECT=alpha-project "$targets/batch.env"
  CHOICE=beta-project run ! mise run projects --add-target <<<dev
  grep -F 'already exists' <<<"$output"
  grep -Fx GOOGLE_CLOUD_PROJECT=alpha-project "$targets/dev.env"
}

@test "projects --add-target writes nothing on cancellation, EOF or an invalid name" {
  run ! mise run projects --add-target <<<''
  CHOICE=alpha-project run ! mise run projects --add-target </dev/null
  CHOICE=alpha-project run ! mise run projects --add-target <<<../escape
  grep -F 'A target needs a name' <<<"$output"
  test ! -e "$targets"
}

@test "an empty project list skips selection and creates no targets" {
  : >projects
  run -0 --separate-stderr mise run projects
  [[ $output == 'No projects found.' ]]
  run -0 --separate-stderr mise run projects --add-target
  [[ $output == 'No projects found.' ]]
  test ! -e choices
  test ! -e "$targets"
}

@test "a failed project listing never offers partial results or creates a target" {
  GCLOUD_EXIT=3 CHOICE=alpha-project run -3 --separate-stderr mise run projects --add-target <<<dev
  grep -F 'Project listing failed' <<<"$stderr"
  [[ $output != *alpha-project* ]]
  test ! -e choices
  test ! -e "$targets"
}
