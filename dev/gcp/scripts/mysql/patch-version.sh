#!/usr/bin/env bash
set -euo pipefail

VERSION="${1:-${VERSION:-MYSQL_8_4}}"
instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

gcloud sql instances patch "${instance_name}" --database-version="${VERSION}"
