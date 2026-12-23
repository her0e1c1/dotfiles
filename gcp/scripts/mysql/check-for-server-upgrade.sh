#!/usr/bin/env bash
set -euo pipefail

: "${MYSQL_USER:?MYSQL_USER is required}"
: "${MYSQL_PWD:?MYSQL_PWD is required}"

OUTPUT_FILE=${OUTPUT_FILE:-upgrade-check.txt}
# Let tee create the report with normal permissions. A file created by mktemp
# in the container would only be readable by root on a Linux host.
report_dir="$(mktemp -d "${OUTPUT_FILE}.XXXXXX")"
trap 'rm -rf -- "$report_dir"' EXIT

# MySQL Shell ignores MYSQL_PWD, so the password goes in on stdin.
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
