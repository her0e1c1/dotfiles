#!/usr/bin/env bash
set -euo pipefail

gcp=$(cd "$(dirname "$0")" && pwd)
file=${2:-$("$gcp/target.sh" "${GCP_TARGET:-}")}
if ! config=$(GCP_TARGET_FILE="$file" MISE_CEILING_PATHS="${gcp%/*}" mise -C "$gcp" run --quiet read-target 2>/dev/null); then
  echo "Cannot read $file. Check the target TOML with gcp edit-target." >&2
  exit 1
fi

if ! jq -e '
  def fields($allowed): . == null or
    (type == "object" and (keys - $allowed == []) and all(.[]; type == "string"));
  def substitutions: . == null or (type == "object" and all(to_entries[];
    (.key | test("^(_[A-Z0-9_]+|REPO_NAME|BRANCH_NAME|TAG_NAME|REVISION_ID|COMMIT_SHA|SHORT_SHA)\\z")) and
    (.value | type == "string")));
  def presets: . == null or (type == "object" and all(to_entries[];
    (.key | test("^[a-zA-Z0-9][a-zA-Z0-9_-]*\\z")) and
    (.value | del(.substitutions) | fields(["trigger","branch","tag","sha"])) and
    (.value.substitutions | substitutions)));
  (del(.cb,.gke,.sql,.billing,.delete_enabled) | fields(["project","location"])) and
  ((.project // "") | test("^([a-z][a-z0-9-]{4,28}[a-z0-9])?\\z")) and
  (.delete_enabled | . == null or type == "boolean") and
  (.gke | fields(["cluster","location"])) and
  (.sql | fields(["instance","user","password","database"])) and
  (.billing | fields(["table"])) and (.cb | presets) and
  all(.. | strings; index("\u0000") == null)
' <<<"$config" >/dev/null 2>&1; then
  echo "Invalid target settings in $file. See gcp edit-target --help and gcp cb --help." >&2
  exit 1
fi

case $1 in
project) jq -r '.project // empty' <<<"$config" ;;
status) jq -r '(.project // ""), (paths(strings) as $p | select(getpath($p) != "") | $p | join("."))' <<<"$config" ;;
presets) jq -r '.cb // {} | keys[]' <<<"$config" ;;
build-presets) jq -c '{project, location, cb}' <<<"$config" ;;
gcloud | sql)
  unset GOOGLE_CLOUD_PROJECT DEFAULT_LOCATION INSTANCE_NAME CLUSTER_NAME GKE_LOCATION BILLING_TABLE DELETE_ENABLED
  unset MYSQL_USER MYSQL_PWD MYSQL_DATABASE
  while IFS= read -r -d '' entry; do
    export "${entry:?}"
  done < <(jq -j --arg mode "$1" '
    {GOOGLE_CLOUD_PROJECT: .project, DEFAULT_LOCATION: .location, INSTANCE_NAME: .sql.instance} +
    (if $mode == "sql" then
      {MYSQL_USER: .sql.user, MYSQL_PWD: .sql.password, MYSQL_DATABASE: .sql.database}
    else
      {CLUSTER_NAME: .gke.cluster, GKE_LOCATION: .gke.location, BILLING_TABLE: .billing.table,
       DELETE_ENABLED: (if .delete_enabled then "ON" else null end)}
    end) | to_entries[] | select(.value != null and .value != "") | "\(.key)=\(.value)\u0000"
  ' <<<"$config")
  shift 2
  exec docker compose "$@"
  ;;
*) exit 2 ;;
esac
