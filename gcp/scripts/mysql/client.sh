#!/usr/bin/env bash
set -euo pipefail

: "${MYSQL_USER:?MYSQL_USER is required}"
: "${MYSQL_PWD:?MYSQL_PWD is required}"

mysql \
  --protocol=TCP \
  -h "$MYSQL_HOST" \
  -P "$MYSQL_PORT" \
  -u "$MYSQL_USER" \
  ${MYSQL_DATABASE:+"$MYSQL_DATABASE"} \
  "$@"
