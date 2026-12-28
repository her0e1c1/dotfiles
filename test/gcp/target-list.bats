#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd "$BATS_TEST_DIRNAME/../../gcp" || return
  cp mise.toml target.sh targets.sh target-value.sh "$BATS_TEST_TMPDIR/"
  cd "$BATS_TEST_TMPDIR" || return
  export HOME="$PWD/home" MISE_TRUSTED_CONFIG_PATHS="$PWD" PATH="$PWD/bin:$PATH"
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
MYSQL_PWD=demo-secret
touch executed
ENV
  echo "GOOGLE_CLOUD_PROJECT='alpha-project'" >"$targets/dev-batch.env"
  echo '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id' >"$targets/empty.env"
}

@test "target list shows each target with its project, or - without one" {
  add_targets
  run -0 --separate-stderr mise run target list
  diff -u - <(echo "$output") <<'EOF'
  NAME       PROJECT
  dev        alpha-project
  dev-batch  alpha-project
  empty      -
EOF
}

@test "target without a command marks only the selected target" {
  add_targets
  GCP_TARGET=dev run -0 --separate-stderr mise run target
  diff -u - <(echo "$output") <<'EOF'
  NAME       PROJECT
* dev        alpha-project
  dev-batch  alpha-project
  empty      -
EOF
}

@test "a selected target without a file marks nothing" {
  add_targets
  GCP_TARGET=missing run -0 --separate-stderr mise run target list
  grep -F alpha-project <<<"$output"
  [[ $output != *'*'* ]]
}

@test "target list prints no other value, runs no target file and starts no container" {
  add_targets
  run -0 --separate-stderr mise run target list
  [[ $output$stderr != *demo-secret* ]]
  test ! -e executed
  test ! -e launched
}

@test "target list says how to add a target when there is none" {
  run -0 --separate-stderr mise run target list
  [[ -z $output ]]
  grep -F "gcp target add" <<<"$stderr"
}
