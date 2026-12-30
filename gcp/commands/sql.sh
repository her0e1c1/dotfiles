#!/usr/bin/env bash
set -euo pipefail

action=${1:-}
usage() {
  case $action in
  proxy)
    echo 'Usage: gcp sql proxy'
    echo 'Restart the Cloud SQL proxy for the selected target.'
    ;;
  mysql-client)
    echo 'Usage: gcp sql mysql-client [-8]'
    echo 'Wait for the proxy and open MySQL. Pass -8 for the MySQL 8.0 client.'
    ;;
  adminer)
    echo 'Usage: gcp sql adminer'
    echo 'Restart Adminer and print its URL on the host.'
    ;;
  schemaspy)
    echo 'Usage: gcp sql schemaspy'
    echo 'Generate a SchemaSpy report in .docker/schemaspy/<target>.'
    ;;
  backup)
    echo 'Usage: gcp sql backup [--description TEXT] [--location LOCATION]'
    echo 'Back up the selected instance and wait for completion. Set --location to choose where the backup is stored.'
    ;;
  upgrade-check)
    echo 'Usage: gcp sql upgrade-check [args...]'
    echo 'Pass options to MySQL Shell and save the report in upgrade-check.<target>.txt.'
    ;;
  down)
    echo 'Usage: gcp sql down'
    echo "Stop the selected target's SQL services and keep the shared credentials."
    ;;
  *)
    cat <<'HELP'
Usage: gcp sql <command> [args...]

Commands:
  proxy          Restart the Cloud SQL proxy
  mysql-client   Start the proxy if needed and open the MySQL client
  adminer        Restart Adminer and print its URL
  schemaspy      Generate a report in .docker/schemaspy/$GCP_TARGET
  backup         Back up the selected instance and wait for completion
  upgrade-check  Check the server for a MySQL upgrade
  down           Stop the selected target's SQL services and keep shared credentials
HELP
    ;;
  esac
}

invalid() {
  usage >&2
  exit 2
}

backup() {
  local -a args=()
  while (($#)); do
    case $1 in
    --description | --location)
      [[ -n ${2:-} && $2 != --* ]] || invalid
      args+=("$1=$2")
      shift
      ;;
    --description=?* | --location=?*) args+=("$1") ;;
    *) invalid ;;
    esac
    shift
  done
  exec ./run.sh bash container/mysql.sh backup ${args[@]+"${args[@]}"}
}

for arg; do
  [[ $arg == -- ]] && break
  if [[ $arg == -h || $arg == --help ]]; then
    usage
    exit 0
  fi
done

case $action in
'') usage ;;
mysql-client)
  client=mysql
  if (($# > 1)); then
    [[ $# == 2 && $2 == -8 ]] || invalid
    client=mysql8
  fi
  exec ./lib/sql.sh run --rm -q "$client"
  ;;
backup) backup "${@:2}" ;;
upgrade-check)
  shift
  [[ ${1:-} != -- ]] || shift
  exec ./lib/sql.sh run --rm -q mysql bash container/mysql.sh upgrade-check "$@"
  ;;
proxy)
  [[ $# == 1 ]] || invalid
  exec ./lib/sql.sh up -d --force-recreate proxy-sql
  ;;
adminer)
  [[ $# == 1 ]] || invalid
  ./lib/sql.sh up -d --wait --force-recreate adminer
  address=$(./lib/sql.sh port adminer 8080)
  echo "Adminer: http://$address/"
  ;;
schemaspy)
  [[ $# == 1 ]] || invalid
  exec ./lib/sql.sh run --rm schemaspy
  ;;
down)
  [[ $# == 1 ]] || invalid
  exec ./lib/sql.sh down
  ;;
*) invalid ;;
esac
