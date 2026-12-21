#!/usr/bin/env bash
set -euo pipefail

instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"
version="${1:-${VERSION:?VERSION or the first argument is required, for example MYSQL_8_4}}"

gcloud sql instances patch "${instance_name}" --database-version="${version}"
