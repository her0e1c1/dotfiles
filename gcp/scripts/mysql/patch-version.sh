#!/usr/bin/env bash
set -euo pipefail

version="${1-${VERSION:-}}"
if [[ $# -gt 1 || -z "$version" || "$version" == -* ]]; then
  echo "usage: patch-version.sh [version] (defaults to VERSION, e.g. MYSQL_8_4)" >&2
  exit 2
fi

project="${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"
instance_name="${INSTANCE_NAME:?INSTANCE_NAME is required}"

echo "Changing the database version of $project/$instance_name to $version" >&2
gcloud sql instances patch "$instance_name" --project="$project" --database-version="$version"
