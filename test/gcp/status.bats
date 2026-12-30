#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$BATS_TEST_TMPDIR/home"
  projects="$HOME/.config/gcp"
  mkdir -p "$projects" bin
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
  printf '# GOOGLE_CLOUD_PROJECT=your-gcp-project-id\n' >"$projects/foo-dev.env"
  cat >>"$projects/foo-dev.env" <<'ENV'
GOOGLE_CLOUD_PROJECT="demo-project"
CLUSTER_NAME=demo-cluster
LOCATION=asia-northeast1-a
INSTANCE_NAME=demo-instance
MYSQL_USER=demo-user
MYSQL_PWD=demo-secret
ENV
}

line() {
  grep -E "^(❌|  ) ($1) " <<<"$output"
}

@test "without a target, the report says to add one and still checks the sign-in" {
  run -0 --separate-stderr ./cli.sh status
  line Target | grep -F '❌ Target   none exists. Run gcp target add'
  line Sign-in | grep -F 'nobody is signed in. Run gcp login'
  line ADC | grep -F 'Run gcp login --adc-only'
  run ! line 'Project|kubectl|SQL services'
}

@test "with a target file but none selected, the report says to select one" {
  configure_all
  run -0 --separate-stderr ./cli.sh status
  line Target | grep -F 'none selected. Run gcp use'
}

@test "a selected target without a file says how to add it" {
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line Target | grep -F 'foo-dev, but ~/.config/gcp/foo-dev.env is missing. Run gcp target add foo-dev'
  run ! line 'Project|kubectl'
  GCP_TARGET=../escape run -0 --separate-stderr ./cli.sh status
  line Target | grep -F '../escape is not a valid name. Run gcp use'
}

@test "invalid UTF-8 in the target leaves independent diagnostics available and private" {
  configure_all
  printf 'MYSQL_PWD=private\377\n' >>"$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line Target | grep -F 'cannot decode ~/.config/gcp/foo-dev.env. Save the file as UTF-8'
  line Docker | grep -F running
  line Sign-in | grep -F 'Run gcp login'
  line ADC | grep -F 'Run gcp login --adc-only'
  [[ -z $stderr && $output != *private* && $output != *demo-secret* ]]
  run ! line 'Project|kubectl|SQL services'
}

@test "a target without read permissions still reports the Docker and sign-in checks" {
  configure_all
  chmod 000 "$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line Target | grep -F 'cannot read ~/.config/gcp/foo-dev.env. Check file permissions'
  line Docker | grep -F running
  line Sign-in | grep -F 'Run gcp login'
  [[ -z $stderr && $output != *demo-secret* ]]
  run ! line 'Project|kubectl|SQL services'
}

@test "a complete setup shows what the commands act on, with no fix and no secret" {
  configure_all
  export ACCOUNT=user@example.com ADC=yes CONTEXT=gke_demo-project_asia-northeast1-a_demo-cluster
  export SERVICES='dev-gcp-foo-dev proxy-sql dev-gcp-foo-dev adminer dev-gcp-foo-prod mysql'
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  diff -u - <(echo "$output") <<'EOF'
   Target          foo-dev
   Project         demo-project
   Cluster keys    CLUSTER_NAME LOCATION set
   Cloud SQL keys  LOCATION INSTANCE_NAME set
   MySQL keys      MYSQL_USER MYSQL_PWD set
   Docker          running
   Sign-in         user@example.com
   ADC             application default credentials exist
   kubectl         gke_demo-project_asia-northeast1-a_demo-cluster
   SQL services    adminer proxy-sql
EOF
  diff -u <(printf '%s\n' bash container/status.sh foo-dev) launched
}

@test "a location alone does not require a GKE cluster or Cloud SQL instance" {
  printf '%s\n' GOOGLE_CLOUD_PROJECT=demo-project LOCATION=asia-northeast1 >"$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line 'Cluster keys' | grep -F 'not set, which only gcp gke auth and gcp gke network need'
  line 'Cloud SQL keys' | grep -F 'not set, which only gcp sql commands need'
  line kubectl | grep -Fx '   kubectl         no context'
}

@test "the report names missing keys and keeps their values private" {
  printf '%s\n' MYSQL_PWD=demo-secret 'export MYSQL_USER=demo-user' CLUSTER_NAME=demo-cluster INSTANCE_NAME=demo-instance >"$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line Project | grep -Fx '❌ Project         GOOGLE_CLOUD_PROJECT is not set. Edit ~/.config/gcp/foo-dev.env'
  line 'Cluster keys' | grep -Fx '❌ Cluster keys    LOCATION missing. Edit ~/.config/gcp/foo-dev.env'
  line 'Cloud SQL keys' | grep -Fx '❌ Cloud SQL keys  LOCATION missing. Edit ~/.config/gcp/foo-dev.env'
  line 'MySQL keys' | grep -F 'MYSQL_USER MYSQL_PWD set'
  line kubectl | grep -Fx '   kubectl         no context'
  line 'SQL services' | grep -F 'none running'
  run ! grep -E 'demo-secret|demo-user|demo-cluster|demo-instance' <<<"$output$stderr"
}

@test "the report treats empty values as missing and checks exact key names" {
  printf '%s\n' MYSQL_USER=me MYSQL_PWD=old 'MYSQL_PWD=""' OLD_MYSQL_PWD=secret >"$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line 'MySQL keys' | grep -F 'MYSQL_PWD missing. Edit ~/.config/gcp/foo-dev.env'
  [[ $output$stderr != *secret* ]]
}

@test "the report reads the last project assignment without running the target file" {
  printf '%s\n' GOOGLE_CLOUD_PROJECT=old-project "export GOOGLE_CLOUD_PROJECT='new-project' # selected" 'touch executed' >"$projects/foo-dev.env"
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line Project | grep -Fx '   Project         new-project'
  test ! -e executed
}

@test "the report shows the project that the shell exports instead of the one of the target" {
  configure_all
  GCP_TARGET=foo-dev CLOUDSDK_CORE_PROJECT=staging run -0 --separate-stderr ./cli.sh status
  line Project | grep -Fx '   Project         staging, from CLOUDSDK_CORE_PROJECT in this shell'
}

@test "a missing kubectl context or a host KUBECONFIG has its fix" {
  configure_all
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line kubectl | grep -F 'no context. Run gcp gke auth'
  GCP_TARGET=foo-dev KUBECONFIG=/tmp/kubeconfig run -0 --separate-stderr ./cli.sh status
  line kubectl | grep -F 'KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG'
}

@test "with Docker not running, the report says so and starts no container" {
  configure_all
  printf '#!/bin/sh\necho "Cannot connect to the Docker daemon" >&2\nexit 1\n' >bin/docker
  GCP_TARGET=foo-dev run -0 --separate-stderr ./cli.sh status
  line Docker | grep -F 'unreachable, so the sign-in, kubectl and SQL services are unknown. Start Docker'
  grep -F 'Cannot connect to the Docker daemon' <<<"$stderr"
  run ! line 'Sign-in|kubectl'
  test ! -e launched
}

@test "a failed probe is reported with its error" {
  printf '#!/bin/sh\necho "account=partial"\necho "pulling image" >&2\necho "pull access denied" >&2\nexit 1\n' >run.sh
  run -0 --separate-stderr ./cli.sh status
  diff -u - <(echo "$output") <<'EOF'
❌ Target  none exists. Run gcp target add
   Docker  running, but the gcloud container failed: pull access denied
EOF
}

@test "the probe ignores host settings and the report reads CRLF output" {
  configure_all
  cat >run.sh <<'EOF'
#!/bin/sh
test -z "$GCP_TARGET" && test -z "${KUBECONFIG+x}" || exit 1
printf 'account=user@example.com\r\nadc=yes\r\ncontext=demo-context\r\n'
EOF
  GCP_TARGET=foo-dev KUBECONFIG=/tmp/kubeconfig run -0 --separate-stderr ./cli.sh status
  line Sign-in | grep -Fx '   Sign-in         user@example.com'
  line ADC | grep -Fx '   ADC             application default credentials exist'
  line kubectl | grep -Fx '❌ kubectl         demo-context, but KUBECONFIG is set, so kubectl stops. Run unset KUBECONFIG'
}
