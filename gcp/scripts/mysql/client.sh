#!/usr/bin/env bash
set -euo pipefail

: "${MYSQL_USER:?MYSQL_USER is required. Set sql.user with gcp edit-target}"
: "${MYSQL_PWD:?MYSQL_PWD is required. Set sql.password with gcp edit-target}"

mysql \
  --protocol=TCP \
  -h "$MYSQL_HOST" \
  -P "$MYSQL_PORT" \
  -u "$MYSQL_USER" \
  ${MYSQL_DATABASE:+"$MYSQL_DATABASE"} \
  "$@"
