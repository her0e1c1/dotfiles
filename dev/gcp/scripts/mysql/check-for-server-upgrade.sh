#!/usr/bin/env bash
set -euo pipefail

OUTPUT_FILE=${OUTPUT_FILE:-upgrade-check.txt}

# MySQL Shell ignores MYSQL_PWD, so the password goes in on stdin.
printf '%s\n' "${MYSQL_PWD}" |
  mysqlsh \
    --mysql \
    --host="${MYSQL_HOST}" \
    --port="${MYSQL_PORT}" \
    --user="${MYSQL_USER}" \
    --passwords-from-stdin \
    -- util check-for-server-upgrade "$@" |
  tee "${OUTPUT_FILE}"
