#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$PWD/home" PATH="$PWD/bin:$PATH"
  unset GCP_TARGET
  targets="$HOME/.config/gcp"
  mkdir -p "$targets" bin
  printf '#!/bin/sh\ntouch "%s/launched"\n' "$PWD" | tee bin/docker >run.sh
  chmod +x bin/docker run.sh
}

add_targets() {
  cat >"$targets/dev.env" <<'ENV'
GOOGLE_CLOUD_PROJECT=old-project
export GOOGLE_CLOUD_PROJECT="alpha-project" # active
LOCATION=us-central1
CLUSTER_NAME=main
MYSQL_PWD=demo-secret
touch executed
ENV
  cat >"$targets/dev-batch.env" <<'ENV'
GOOGLE_CLOUD_PROJECT='alpha-project'
export LOCATION="asia-northeast1-a"
CLUSTER_NAME=main
ENV
  echo '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id' >"$targets/empty.env"
}

@test "target list distinguishes locations within one project and shows - for missing values" {
  add_targets
  run -0 --separate-stderr ./cli.sh target list
  diff -u - <(echo "$output") <<'EOF'
  NAME       PROJECT        LOCATION           CLUSTER
  dev        alpha-project  us-central1        main
  dev-batch  alpha-project  asia-northeast1-a  main
  empty      -              -                  -
EOF
}

@test "target list accepts spaced assignments with CRLF and skips hidden or spaced file names" {
  printf '  export GOOGLE_CLOUD_PROJECT = "alpha-project"  # selected\r\n' >"$targets/dev.env"
  touch "$targets/.hidden.env" "$targets/two words.env"
  run -0 --separate-stderr ./cli.sh target list
  diff -u - <(echo "$output") <<'EOF'
  NAME  PROJECT        LOCATION  CLUSTER
  dev   alpha-project  -         -
EOF
}

@test "target without a command marks only the selected target" {
  add_targets
  GCP_TARGET=dev run -0 --separate-stderr ./cli.sh target
  diff -u - <(echo "$output") <<'EOF'
  NAME       PROJECT        LOCATION           CLUSTER
* dev        alpha-project  us-central1        main
  dev-batch  alpha-project  asia-northeast1-a  main
  empty      -              -                  -
EOF
}

@test "a selected target without a file marks nothing" {
  add_targets
  GCP_TARGET=missing run -0 --separate-stderr ./cli.sh target list
  grep -F alpha-project <<<"$output"
  [[ $output != *'*'* ]]
}

@test "target list marks only the exact name when two targets look like the same number" {
  touch "$targets/01.env" "$targets/1.env"
  GCP_TARGET=01 run -0 --separate-stderr ./cli.sh target list
  diff -u - <(echo "$output") <<'EOF'
  NAME  PROJECT  LOCATION  CLUSTER
* 01    -        -         -
  1     -        -         -
EOF
}

@test "target list prints no other value, runs no target file and starts no container" {
  add_targets
  run -0 --separate-stderr ./cli.sh target list
  [[ $output$stderr != *demo-secret* ]]
  test ! -e executed
  test ! -e launched
}

@test "target list says how to add a target when there is none" {
  run -0 --separate-stderr ./cli.sh target list
  [[ -z $output ]]
  grep -F "gcp target add" <<<"$stderr"
}

stub_projects() {
  cp "$BATS_TEST_DIRNAME/../../gcp/run.sh" run.sh
  printf 'alpha-project\tAlpha Team\nbeta-project\tBeta Team\n' >projects
  cat >bin/docker <<'SH'
#!/bin/bash
echo "$*" >>calls
cat projects
exit "${GCLOUD_EXIT:-0}"
SH
}

@test "target list --all adds the project names and the projects without a target" {
  add_targets
  echo GOOGLE_CLOUD_PROJECT=hidden-project >"$targets/hidden.env"
  stub_projects
  GCP_TARGET=dev run -0 --separate-stderr ./cli.sh target list --all
  diff -u - <(echo "$output") <<'EOF'
  NAME       PROJECT         LOCATION           CLUSTER  PROJECT_NAME
* dev        alpha-project   us-central1        main     Alpha Team
  dev-batch  alpha-project   asia-northeast1-a  main     Alpha Team
  empty      -               -                  -        -
  hidden     hidden-project  -                  -        -
  -          beta-project    -                  -        Beta Team
EOF
  test "$(wc -l <calls)" -eq 1
  grep -F 'gcloud projects list' calls
}

@test "target list --all shows the projects before the first target exists, whatever GCP_TARGET says" {
  stub_projects
  GCP_TARGET=missing run -0 --separate-stderr ./cli.sh target list --all
  diff -u - <(echo "$output") <<'EOF'
  NAME  PROJECT        LOCATION  CLUSTER  PROJECT_NAME
  -     alpha-project  -         -        Alpha Team
  -     beta-project   -         -        Beta Team
EOF
  [[ -z $stderr ]]
}

@test "target list --all fails without a partial table when the project listing fails" {
  add_targets
  stub_projects
  GCLOUD_EXIT=3 run -3 --separate-stderr ./cli.sh target list --all
  [[ -z $output ]]
}

@test "target list --all keeps the targets when the account has no projects" {
  add_targets
  stub_projects
  : >projects
  run -0 --separate-stderr ./cli.sh target list --all
  grep -E '^  dev +alpha-project +us-central1 +main +-$' <<<"$output"
}

@test "target list keeps numeric names distinct and excludes secret values" {
  printf '%s\n' GOOGLE_CLOUD_PROJECT=one-project MYSQL_PWD=top-secret >"$targets/01.env"
  echo GOOGLE_CLOUD_PROJECT=other-project >"$targets/1.env"
  GCP_TARGET=01 run -0 --separate-stderr ./cli.sh target list
  grep -E '^\* 01 +one-project ' <<<"$output"
  grep -E '^  1 +other-project ' <<<"$output"
  [[ $output$stderr != *top-secret* ]]
  test ! -e launched
}
