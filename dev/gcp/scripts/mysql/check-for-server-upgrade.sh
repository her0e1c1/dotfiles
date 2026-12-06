#!/usr/bin/env bash
set -euo pipefail

OUTPUT_FILE=${OUTPUT_FILE:-upgrade-check.txt}

mysqlsh \
  --mysql \
  --host="${MYSQL_HOST}" \
  --port="${MYSQL_PORT}" \
  --user="${MYSQL_USER}" \
  -- util check-for-server-upgrade \
  ${TARGET_VERSION:+--target-version="${TARGET_VERSION}"} |
  tee "${OUTPUT_FILE}"
