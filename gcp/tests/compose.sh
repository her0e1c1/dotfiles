#!/usr/bin/env bash
# Exercise Compose interpolation without reading the user's .env or starting services.
set -euo pipefail

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp compose.sh compose*.yaml "$tmp/"
cd "$tmp"
export COMPOSE_PROJECT_NAME=wrong-project COMPOSE_FILE=missing.yaml
export GOOGLE_CLOUD_PROJECT=wrong-project CLUSTER_NAME=wrong-cluster GKE_LOCATION=wrong-zone
export INSTANCE_NAME=wrong-instance DEFAULT_LOCATION=wrong-region MYSQL_PWD=wrong-password
export BACKUP_INSTANCE=wrong-source VERSION=wrong-version MACHINE_TYPE=wrong-tier

[[ $(./compose.sh cli config --services) == gcloud ]]
cat >.env <<'ENV'
COMPOSE_PROJECT_NAME=other-project
GOOGLE_CLOUD_PROJECT=demo-project
CLUSTER_NAME=demo-cluster
GKE_LOCATION=asia-northeast1-a
ENV
./compose.sh ops config --format json | jq -e '
  .name == "dev-gcp" and (.services | keys == ["gcloud"]) and
  (.services.gcloud.environment |
    .CLOUDSDK_CORE_PROJECT == "demo-project" and .GOOGLE_CLOUD_PROJECT == "demo-project" and
    .CLUSTER_NAME == "demo-cluster" and .GKE_LOCATION == "asia-northeast1-a" and
    .INSTANCE_NAME == null and .BACKUP_INSTANCE == null and .DEFAULT_LOCATION == null and
    .MACHINE_TYPE == null and .VERSION == null and .MYSQL_PWD == null)' >/dev/null

if ./compose.sh sql config --quiet 2>"$tmp/error"; then
  echo 'SQL clients must require connection settings' >&2
  exit 1
fi
grep -Fq 'DEFAULT_LOCATION is required' "$tmp/error"
cat >>.env <<'ENV'
DEFAULT_LOCATION=asia-northeast1
INSTANCE_NAME=demo-instance
MYSQL_PWD=demo-password
ENV
./compose.sh sql config --format json | jq -e '
  .services as $s |
  .name == "dev-gcp" and
  $s["proxy-sql"].command[-1] == "demo-project:asia-northeast1:demo-instance" and
  ([$s.mysql,$s.schemaspy,$s.adminer] | all(
    .environment.MYSQL_HOST == "proxy-sql" and .environment.MYSQL_PWD == "demo-password"))' >/dev/null
echo "Compose selected the configured project, cluster and SQL instance. CLI and GKE work without SQL settings."
