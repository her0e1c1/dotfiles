#!/usr/bin/env bash
set -euo pipefail

if [[ $# -ne 1 ]]; then
  echo "usage: $0 DATABASE_VERSION (for example MYSQL_8_4)" >&2
  echo "A major version upgrade cannot be undone." >&2
  exit 1
fi

if [[ -z "${CLOUDSQL_CONNECTION_NAME:-}" ]]; then
  echo "CLOUDSQL_CONNECTION_NAME is required" >&2
  exit 1
fi

instance_name="${CLOUDSQL_CONNECTION_NAME##*:}"

gcloud sql instances patch "${instance_name}" --database-version="${1}"
