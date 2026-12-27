#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  cp mise.toml status.sh target.sh target-env.sh "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  projects="$HOME/.config/gcp"
  mkdir -p "$projects" bin
  ln -s "$(command -v taplo)" bin/taplo
  export PATH="$PWD/bin:$PATH"
  unset GCP_TARGET KUBECONFIG CLOUDSDK_CORE_PROJECT
  export ACCOUNT='' ADC=no CONTEXT=''
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s\\n" "$@" >launched\necho "account=$ACCOUNT"\necho "adc=$ADC"\n[ -z "$3" ] || echo "context=$CONTEXT"\n' >run.sh
  export SERVICES='dev-gcp-foo-prod proxy-sql'
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s %%s\\n" $SERVICES\n' >bin/docker
  chmod +x run.sh bin/docker
}

configure_all() {
  printf '# project = "your-gcp-project-id"\n' >"$projects/foo-dev.toml"
  cat >>"$projects/foo-dev.toml" <<'TOML'
project = "demo-project"
cluster_name = "demo-cluster"
gke_location = "asia-northeast1-a"
default_location = "asia-northeast1"
instance_name = "demo-instance"
mysql_user = "demo-user"
mysql_pwd = "demo-secret"
TOML
}

line() {
  grep -E "^(❌|  ) ($1) " <<<"$output"
}

@test "without a target, the report says to add one and still checks the sign-in" {
  run -0 --separate-stderr mise run status
  line Target | grep -F '❌ Target   none exists. Run gcp add-target NAME --project PROJECT_ID, then gcp_use NAME'
  line Sign-in | grep -F 'nobody is signed in. Run gcp login'
  line ADC | grep -F 'Run gcp login_adc'
  run ! line 'Project|kubectl|SQL services'
}

@test "with a target file but none selected, the report says to select one" {
  configure_all
  run -0 --separate-stderr mise run status
  line Target | grep -F 'none selected. Run gcp_use'
}

@test "a selected target without a file says how to add it" {
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Target | grep -F 'foo-dev, but ~/.config/gcp/foo-dev.toml is missing. Run gcp add-target foo-dev --project PROJECT_ID'
  run ! line 'Project|kubectl'
  GCP_TARGET=../escape run -0 --separate-stderr mise run status
  line Target | grep -F '../escape is not a valid name. Run gcp_use'
}

@test "a complete setup shows what the commands act on, with no fix and no secret" {
  configure_all
  export ACCOUNT=user@example.com ADC=yes CONTEXT=gke_demo-project_asia-northeast1-a_demo-cluster
  export SERVICES='dev-gcp-foo-dev proxy-sql dev-gcp-foo-dev adminer dev-gcp-foo-prod mysql'
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  diff -u - <(echo "$output") <<'EOF'
   Target          foo-dev
   Project         demo-project
   Cluster keys    cluster_name gke_location set
   Cloud SQL keys  default_location instance_name set
   MySQL keys      mysql_user mysql_pwd set
   Docker          running
   Sign-in         user@example.com
   ADC             application default credentials exist
   kubectl         gke_demo-project_asia-northeast1-a_demo-cluster
   SQL services    adminer proxy-sql
EOF
  diff -u <(printf '%s\n' bash scripts/status/probe.sh foo-dev) launched
}

@test "the report names missing keys and keeps their values private" {
  printf '%s\n' 'project = "demo-project"' 'mysql_pwd = "demo-secret"' 'mysql_user = "demo-user"' \
    'gke_location = "asia-northeast1-a"' >"$projects/foo-dev.toml"
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Project | grep -Fx '   Project         demo-project'
  line 'Cluster keys' | grep -F 'cluster_name missing. Edit ~/.config/gcp/foo-dev.toml'
  line 'Cloud SQL keys' | grep -F 'not set, which only the sql- tasks need'
  line 'MySQL keys' | grep -F 'mysql_user mysql_pwd set'
  line kubectl | grep -Fx '   kubectl         no context'
  line 'SQL services' | grep -F 'none running'
  run ! grep -E 'demo-secret|demo-user|asia-northeast1' <<<"$output$stderr"
}

@test "an invalid target file is reported with its error, without its values or the checks that need it" {
  printf '%s\n' 'project = "demo-project"' 'MYSQL_PWD = "demo-secret"' >"$projects/foo-dev.toml"
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Target | grep -F '❌ Target   foo-dev, but ~/.config/gcp/foo-dev.toml: unknown key MYSQL_PWD.'
  line Target | grep -F '. Edit ~/.config/gcp/foo-dev.toml'
  run ! line 'Project|Cluster keys|kubectl|SQL services'
  run ! grep -F demo-secret <<<"$output$stderr"
  echo 'mysql_pwd = "demo-secret"' >"$projects/foo-dev.toml"
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Target | grep -F 'foo-dev, but ~/.config/gcp/foo-dev.toml: project is required. Set it with gcp edit-target. Edit ~/.config/gcp/foo-dev.toml'
}

@test "the report shows the project that the shell exports instead of the one of the target" {
  configure_all
  GCP_TARGET=foo-dev CLOUDSDK_CORE_PROJECT=staging run -0 --separate-stderr mise run status
  line Project | grep -Fx '   Project         staging, from CLOUDSDK_CORE_PROJECT in this shell'
}

@test "a missing kubectl context or a host KUBECONFIG has its fix" {
  configure_all
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line kubectl | grep -F 'no context. Run gcp gke'
  GCP_TARGET=foo-dev KUBECONFIG=/tmp/kubeconfig run -0 --separate-stderr mise run status
  line kubectl | grep -F 'KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG'
}

@test "with Docker not running, the report says so and starts no container" {
  configure_all
  printf '#!/bin/sh\necho "Cannot connect to the Docker daemon" >&2\nexit 1\n' >bin/docker
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Docker | grep -F 'unreachable, so the sign-in, kubectl and SQL services are unknown. Start Docker'
  grep -F 'Cannot connect to the Docker daemon' <<<"$stderr"
  run ! line 'Sign-in|kubectl'
  test ! -e launched
}

@test "a failed probe is reported with its error" {
  printf '#!/bin/sh\necho "pull access denied" >&2\nexit 1\n' >run.sh
  run -0 --separate-stderr mise run status
  line Docker | grep -F 'running, but the gcloud container failed: pull access denied'
}
