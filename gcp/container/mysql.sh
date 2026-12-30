#!/usr/bin/env bash
set -euo pipefail

: "${MYSQL_USER:?MYSQL_USER is required}"
: "${MYSQL_PWD:?MYSQL_PWD is required}"

case $1 in
client)
  exec mysql \
    --protocol=TCP \
    -h "$MYSQL_HOST" \
    -P "$MYSQL_PORT" \
    -u "$MYSQL_USER" \
    ${MYSQL_DATABASE:+"$MYSQL_DATABASE"} \
    "${@:2}"
  ;;
upgrade-check)
  printf '%s\n' "$MYSQL_PWD" |
    mysqlsh \
      --mysql \
      --host="$MYSQL_HOST" \
      --port="$MYSQL_PORT" \
      --user="$MYSQL_USER" \
      --passwords-from-stdin \
      -- util check-for-server-upgrade "${@:2}"
  ;;
*) exit 2 ;;
esac
