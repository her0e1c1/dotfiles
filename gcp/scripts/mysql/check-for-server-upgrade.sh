#!/usr/bin/env bash
set -euo pipefail

: "${MYSQL_USER:?MYSQL_USER is required. Set sql.user with gcp edit-target}"
: "${MYSQL_PWD:?MYSQL_PWD is required. Set sql.password with gcp edit-target}"

: "${OUTPUT_FILE:?OUTPUT_FILE is required}"
report_dir="$(mktemp -d "${OUTPUT_FILE}.XXXXXX")"
trap 'rm -rf -- "$report_dir"' EXIT

printf '%s\n' "${MYSQL_PWD}" |
  mysqlsh \
    --mysql \
    --host="${MYSQL_HOST}" \
    --port="${MYSQL_PORT}" \
    --user="${MYSQL_USER}" \
    --passwords-from-stdin \
    -- util check-for-server-upgrade "$@" |
  tee "$report_dir/report"
mv -- "$report_dir/report" "$OUTPUT_FILE"
