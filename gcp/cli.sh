#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'HELP'
Usage: gcp <command> [args...]

Commands:
  use        Select or clear the target for this Bash shell
  target     List, add, copy, edit or remove local targets
  status     Check the selected target, credentials and Kubernetes context
  login      Sign in to the shared gcloud CLI or set application default credentials
  auth       Manage the credentials shared by all targets
  setup      Set up resource inventory or billing exports
  resources  Summarize resources or list one service across locations
  audit      Find who changed or deleted a resource
  billing    Show resource costs for an invoice month
  gke        Fetch cluster credentials, authorize an IP or forward a port
  sql        Manage Cloud SQL clients, backups and local services
  trigger    List, inspect or run Cloud Build triggers
  pubsub     Listen to messages on a Pub/Sub topic
  dev        Open Bash in the gcloud container in this directory

Run gcp <command> --help for details. Scripts select a target with GCP_TARGET.
HELP
}

invalid() {
  echo "Usage: gcp $1" >&2
  exit 2
}

wants_help() {
  local arg
  for arg; do
    [[ $arg == -h || $arg == --help ]] && return 0
  done
  return 1
}

resources() {
  local syntax='resources [--all | --service NAME]'
  local -a args=()
  if wants_help "$@"; then
    echo "Usage: gcp $syntax"
    echo "Summarize common resources across locations, including stopped instances."
    echo "Use --all for every searchable type or --service for details, e.g. compute or apps.k8s.io."
    echo "Run gcp setup resources to enable Cloud Asset. Recent changes may take time to appear."
    return
  fi
  while (($#)); do
    case $1 in
    --all | --service=*) args+=("$1") ;;
    --service)
      [[ $# -ge 2 && $2 != -* ]] || invalid "$syntax"
      args+=("--service=$2")
      shift
      ;;
    *) invalid "$syntax" ;;
    esac
    shift
  done
  ((${#args[@]} <= 1)) || invalid "$syntax"
  exec ./run.sh container/resources.py ${args[@]+"${args[@]}"}
}

billing() {
  local syntax='billing [--month YYYY-MM] [--limit N]'
  local -a args=()
  if wants_help "$@"; then
    echo "Usage: gcp $syntax"
    echo "Show resources by net cost from the detailed BigQuery export. Run gcp setup billing first."
    echo "Defaults to the current invoice month in Pacific time and the top 50 resources."
    return
  fi
  while (($#)); do
    case $1 in
    --month=* | --limit=*) args+=("$1") ;;
    --month | --limit)
      [[ $# -ge 2 && $2 != -* ]] || invalid "$syntax"
      args+=("$1=$2")
      shift
      ;;
    *) invalid "$syntax" ;;
    esac
    shift
  done
  exec ./run.sh bash container/billing.sh costs ${args[@]+"${args[@]}"}
}

audit() {
  local syntax='audit [--since DURATION]' since=24h
  if wants_help "$@"; then
    echo "Usage: gcp $syntax"
    echo "Search Admin Activity for the last 24h. Use a duration such as 30m, 24h or 7d."
    echo "Choose a service, resource, operation and entry. Enter shows details in JST and a Logs Explorer link."
    echo "Ctrl-L loads more than the latest 1,000 entries. Esc cancels."
    return
  fi
  while (($#)); do
    case $1 in
    --since=*) since=${1#*=} ;;
    --since)
      [[ $# -ge 2 && $2 != -* ]] || invalid "$syntax"
      since=$2
      shift
      ;;
    *) invalid "$syntax" ;;
    esac
    shift
  done
  exec python3 commands/audit.py "$since"
}

pubsub() {
  case ${1:-} in
  '' | -h | --help)
    printf '%s\n' 'Usage: gcp pubsub <command>' '' 'Commands:' '  listen  Print messages from a topic until stopped'
    ;;
  listen)
    shift
    if wants_help "$@"; then
      echo 'Usage: gcp pubsub listen TOPIC'
      echo 'Use a topic ID or a full name such as projects/foo/topics/events. The temporary subscription is removed on exit.'
      exit 0
    fi
    [[ $# == 1 && -n $1 && $1 != -* ]] || invalid 'pubsub listen TOPIC'
    exec ./run.sh bash container/pubsub.sh "$1"
    ;;
  *) invalid 'pubsub listen TOPIC' ;;
  esac
}

export DOCKER_CLI_HINTS=false
command=${1:-}
if (($#)); then shift; fi
if [[ $command == dev ]]; then
  if wants_help "$@"; then
    echo 'Usage: gcp dev'
    echo 'Open Bash in the gcloud container in the current directory.'
    exit 0
  fi
  (($# == 0)) || invalid dev
  exec "$(dirname "$0")/run.sh" bash
fi

cd -- "$(dirname "$0")"
case $command in
'' | -h | --help) usage ;;
use | target) exec bash commands/target.sh "$command" "$@" ;;
login | auth) exec bash commands/auth.sh "$command" "$@" ;;
status | setup | gke | sql) exec bash "commands/$command.sh" "$@" ;;
trigger)
  if [[ ! -x .venv/bin/python ]]; then
    echo "Run mise run gcp:sync in the dotfiles checkout first." >&2
    exit 1
  fi
  exec .venv/bin/python -E src "$command" "$@"
  ;;
resources) resources "$@" ;;
billing) billing "$@" ;;
audit) audit "$@" ;;
pubsub) pubsub "$@" ;;
*)
  echo "Unknown gcp command: $command" >&2
  usage >&2
  exit 2
  ;;
esac
