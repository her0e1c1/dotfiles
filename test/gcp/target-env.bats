#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  reader="$BATS_TEST_DIRNAME/../../gcp/target-env.sh"
  export HOME="$BATS_TEST_TMPDIR"
  cd -- "$HOME" || return
  targets="$HOME/.config/gcp"
  mkdir -p "$targets"
}

settings() {
  "$reader" dev bash -c 'for name; do printf "%s=%s\n" "$name" "${!name-unset}"; done' _ "$@"
}

@test "each key of a target becomes the variable that the commands read" {
  cat >"$targets/dev.toml" <<'TOML'
project = "demo-project"
delete_enabled = true
default_location = "asia-northeast1"
cluster_name = "demo-cluster"
gke_location = "asia-northeast1-a"
instance_name = "demo-instance"
billing_table = "demo.billing.gcp_billing_export_resource_v1_X"
mysql_user = "demo-user"
mysql_pwd = "demo-password"
mysql_database = "demo"
TOML
  run -0 settings GOOGLE_CLOUD_PROJECT DELETE_ENABLED DEFAULT_LOCATION CLUSTER_NAME GKE_LOCATION \
    INSTANCE_NAME BILLING_TABLE MYSQL_USER MYSQL_PWD MYSQL_DATABASE
  diff -u - <(echo "$output") <<'EOF'
GOOGLE_CLOUD_PROJECT=demo-project
DELETE_ENABLED=ON
DEFAULT_LOCATION=asia-northeast1
CLUSTER_NAME=demo-cluster
GKE_LOCATION=asia-northeast1-a
INSTANCE_NAME=demo-instance
BILLING_TABLE=demo.billing.gcp_billing_export_resource_v1_X
MYSQL_USER=demo-user
MYSQL_PWD=demo-password
MYSQL_DATABASE=demo
EOF
}

@test "values reach the command as written, and no value runs" {
  # shellcheck disable=SC2016
  cat >"$targets/dev.toml" <<'TOML'
project = "demo-project" # the shared project
mysql_user = "$(touch ran) `touch ran`"
mysql_pwd = 'a$b"c #d e\n'
mysql_database = "line one\nline \"two\""
TOML
  run -0 settings MYSQL_USER MYSQL_PWD MYSQL_DATABASE
  # shellcheck disable=SC2016
  diff -u - <(echo "$output") <<'EOF'
MYSQL_USER=$(touch ran) `touch ran`
MYSQL_PWD=a$b"c #d e\n
MYSQL_DATABASE=line one
line "two"
EOF
  test ! -e ran
}

@test "the shell's values of the keys are ignored, and false leaves deletion off" {
  printf '%s\n' 'project = "demo-project"' 'delete_enabled = false' >"$targets/dev.toml"
  export GOOGLE_CLOUD_PROJECT=wrong DELETE_ENABLED=ON CLUSTER_NAME=wrong MYSQL_PWD=wrong
  run -0 settings GOOGLE_CLOUD_PROJECT DELETE_ENABLED CLUSTER_NAME MYSQL_PWD
  diff -u - <(echo "$output") <<'EOF'
GOOGLE_CLOUD_PROJECT=demo-project
DELETE_ENABLED=unset
CLUSTER_NAME=unset
MYSQL_PWD=unset
EOF
}

@test "an invalid target stops before the command and names the file and the key" {
  check() {
    printf '%s\n' "${@:2}" >"$targets/dev.toml"
    run -2 --separate-stderr "$reader" dev touch ran
    [[ $stderr == *"$1"* ]] || {
      echo "expected '$1' in: $stderr"
      return 1
    }
    test ! -e ran
  }
  check "$targets/dev.toml: unknown key GOOGLE_CLOUD_PROJECT. The keys are project, delete_enabled," \
    'GOOGLE_CLOUD_PROJECT = "demo-project"'
  check "$targets/dev.toml: unknown key zone." 'project = "demo-project"' 'zone = "a"'
  check "$targets/dev.toml: unknown key gke." 'project = "demo-project"' '[gke]' 'cluster = "a"'
  check "$targets/dev.toml: project must be a string." 'project = 1'
  check "$targets/dev.toml: delete_enabled must be a boolean." 'project = "demo-project"' 'delete_enabled = "ON"'
  check "$targets/dev.toml: mysql_pwd must not contain a NUL character." 'project = "demo-project"' 'mysql_pwd = "a\u0000PATH=/tmp"'
  check "$targets/dev.toml: project is required. Set it with gcp edit-target." 'mysql_pwd = "secret"'
  check "$targets/dev.toml: project is required." 'project = ""'
  check "$targets/dev.toml" 'project = demo-project'
}

@test "a missing or unsafe target name stops before the command" {
  run -2 --separate-stderr "$reader" qa touch ran
  [[ $stderr == "Missing $targets/qa.toml. Create it with: gcp add-target qa --project PROJECT_ID" ]]
  run -2 --separate-stderr "$reader" ../escape touch ran
  [[ $stderr == 'A target needs a name like dev'* ]]
  run -2 --separate-stderr "$reader" qa
  [[ $stderr == Usage:* ]]
  test ! -e ran
}

@test "taplo and jq resolve from gcp, and the command runs in the caller's directory" {
  local tool
  mkdir bin project
  for tool in taplo jq; do
    printf '#!/usr/bin/env bash\n[[ ! -e refuse-tools ]] || exit 1\nexec %q "$@"\n' "$(command -v "$tool")" >"bin/$tool"
    chmod +x "bin/$tool"
  done
  touch project/refuse-tools
  echo 'project = "demo-project"' >"$targets/dev.toml"
  cd project || return
  PATH="$HOME/bin:$PATH" run -0 "$reader" dev bash -c 'echo "$GOOGLE_CLOUD_PROJECT $PWD"'
  [[ $output == "demo-project $PWD" ]]
}
