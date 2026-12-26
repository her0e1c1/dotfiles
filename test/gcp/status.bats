#!/usr/bin/env bats
# mise runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Check the report of the status task in each state of a machine. Stubs stand in for Docker and the
# launcher, so no test starts a container or reads the real sign-in.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  cp mise.toml status.sh target.sh "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  projects="$HOME/.config/gcp"
  mkdir -p "$projects" bin
  export PATH="$PWD/bin:$PATH"
  unset GCP_TARGET KUBECONFIG CLOUDSDK_CORE_PROJECT
  # The launcher prints what the probe would read, from these variables, and records its arguments.
  # By default nobody is signed in.
  export ACCOUNT='' ADC=no CONTEXT=''
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s\\n" "$@" >launched\necho "account=$ACCOUNT"\necho "adc=$ADC"\n[ -z "$3" ] || echo "context=$CONTEXT"\n' >run.sh
  # docker ps lists the running services by Compose project. Another target's proxy runs too.
  export SERVICES='dev-gcp-foo-prod proxy-sql'
  # shellcheck disable=SC2016
  printf '#!/bin/sh\nprintf "%%s %%s\\n" $SERVICES\n' >bin/docker
  chmod +x run.sh bin/docker
}

# Writes a target file with every key, and secret values that the report must never print.
configure_all() {
  cat >"$projects/foo-dev.env" <<'ENV'
# GOOGLE_CLOUD_PROJECT=your-gcp-project-id
GOOGLE_CLOUD_PROJECT="demo-project"
# ENVIRONMENT=dev
ENVIRONMENT=stg
CLUSTER_NAME=demo-cluster
GKE_LOCATION=asia-northeast1-a
DEFAULT_LOCATION=asia-northeast1
INSTANCE_NAME=demo-instance
MYSQL_USER=demo-user
MYSQL_PWD=demo-secret
ENV
}

# Prints the report lines whose label matches the extended regular expression $1.
line() {
  grep -E "^(❌|  ) ($1) " <<<"$output"
}

@test "without a target, the report says to add one and still checks the sign-in" {
  run -0 --separate-stderr mise run status
  line Target | grep -F '❌ Target   none exists. Run gcp add-target NAME --project PROJECT_ID, then gcp_use NAME'
  line Sign-in | grep -F 'nobody is signed in. Run gcp login'
  line ADC | grep -F 'Run gcp login_adc'
  run ! line 'Project|Environment|kubectl|SQL services'
}

@test "with a target file but none selected, the report says to select one" {
  configure_all
  run -0 --separate-stderr mise run status
  line Target | grep -F 'none selected. Run gcp_use'
}

@test "a selected target without a file says how to add it" {
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Target | grep -F 'foo-dev, but ~/.config/gcp/foo-dev.env is missing. Run gcp add-target foo-dev --project PROJECT_ID'
  run ! line 'Project|Environment|kubectl'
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
   Environment     stg
   Cluster keys    CLUSTER_NAME GKE_LOCATION set
   Cloud SQL keys  DEFAULT_LOCATION INSTANCE_NAME set
   MySQL keys      MYSQL_USER MYSQL_PWD set
   Docker          running
   Sign-in         user@example.com
   ADC             application default credentials exist
   kubectl         gke_demo-project_asia-northeast1-a_demo-cluster
   SQL services    adminer proxy-sql
EOF
  # The probe runs without a target file, which it does not need, and reads the target's kubeconfig.
  diff -u <(printf '%s\n' bash scripts/status/probe.sh foo-dev) launched
}

@test "the report names missing keys but never prints a value other than the project and the environment" {
  printf '%s\n' MYSQL_PWD=demo-secret 'export MYSQL_USER=demo-user' GKE_LOCATION=asia-northeast1-a >"$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
  line Project | grep -Fx '❌ Project         GOOGLE_CLOUD_PROJECT is not set. Edit ~/.config/gcp/foo-dev.env'
  line Environment | grep -Fx '   Environment     not set'
  line 'Cluster keys' | grep -F 'CLUSTER_NAME missing. Edit ~/.config/gcp/foo-dev.env'
  line 'Cloud SQL keys' | grep -F 'not set, which only the sql- tasks need'
  line 'MySQL keys' | grep -F 'MYSQL_USER MYSQL_PWD set'
  # Without the cluster keys, gcp gke cannot fetch a context, so the report does not suggest it.
  line kubectl | grep -Fx '   kubectl         no context'
  line 'SQL services' | grep -F 'none running'
  run ! grep -E 'demo-secret|demo-user|asia-northeast1' <<<"$output$stderr"
}

@test "the report shows the project that the shell exports instead of the one of the target" {
  configure_all
  GCP_TARGET=foo-dev CLOUDSDK_CORE_PROJECT=staging run -0 --separate-stderr mise run status
  line Project | grep -Fx '   Project         staging, from CLOUDSDK_CORE_PROJECT in this shell'
}

@test "the report shows the last environment and never prints an unknown one" {
  configure_all
  for environment in dev staging pro prd prod production; do
    echo "ENVIRONMENT=$environment" >>"$projects/foo-dev.env"
    GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
    line Environment | grep -Fx "   Environment     $environment"
  done
  for unknown in demo-secret '"prod"'; do
    echo "ENVIRONMENT=$unknown" >>"$projects/foo-dev.env"
    GCP_TARGET=foo-dev run -0 --separate-stderr mise run status
    line Environment | grep -Fx '❌ Environment     ENVIRONMENT is not dev, stg, staging, pro, prd, prod or production. Edit ~/.config/gcp/foo-dev.env'
    run ! grep -F demo-secret <<<"$output$stderr"
  done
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
