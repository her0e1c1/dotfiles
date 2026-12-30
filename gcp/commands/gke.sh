#!/usr/bin/env bash
set -euo pipefail

action=${1:-}
usage() {
  case $action in
  auth)
    echo 'Usage: gcp gke auth'
    echo 'Fetch credentials for the cluster at the configured LOCATION.'
    ;;
  network)
    echo 'Usage: gcp gke network [--dry-run]'
    echo 'Authorize the current public IP. Pass --dry-run to preview changes to GKE and the local IP record.'
    ;;
  port-forward)
    echo 'Usage: gcp gke port-forward [-n|--namespace NAME] [--context CONTEXT] RESOURCE [LOCAL:]REMOTE'
    echo 'Forward a loopback port to a pod or service until Ctrl-C, e.g. gcp gke port-forward svc/web 8080:80.'
    ;;
  *)
    cat <<'HELP'
Usage: gcp gke <command> [args...]

Commands:
  auth          Fetch the configured cluster credentials
  network       Authorize the current public IP for the GKE control plane
  port-forward  Forward a host loopback port to a pod or service
HELP
    ;;
  esac
}

invalid() {
  usage >&2
  exit 2
}

port_forward() {
  local namespace='' context='' resource='' port='' local_port
  while (($#)); do
    case $1 in
    -n | --namespace | --context)
      [[ -n ${2:-} && $2 != -* ]] || invalid
      if [[ $1 == --context ]]; then
        context=$2
      else
        namespace=$2
      fi
      shift
      ;;
    --namespace=?*) namespace=${1#*=} ;;
    --context=?*) context=${1#*=} ;;
    -* | '') invalid ;;
    *)
      if [[ -z $resource ]]; then
        resource=$1
      elif [[ -z $port ]]; then
        port=$1
      else
        invalid
      fi
      ;;
    esac
    shift
  done

  local_port=${port%%:*}
  [[ $local_port =~ ^[0-9]+$ ]] || invalid
  echo "port-forward: open 127.0.0.1:$local_port on the host." >&2
  exec ./run.sh --publish "$local_port" kubectl port-forward --address 0.0.0.0 \
    ${namespace:+--namespace "$namespace"} \
    ${context:+--context "$context"} \
    "$resource" "$port"
}

for arg; do
  if [[ $arg == -h || $arg == --help ]]; then
    usage
    exit 0
  fi
done

case $action in
'') usage ;;
auth)
  [[ $# == 1 ]] || invalid
  exec ./run.sh bash container/gke.sh auth
  ;;
network)
  [[ $# == 1 || ($# == 2 && $2 == --dry-run) ]] || invalid
  exec ./run.sh bash container/gke.sh "$@"
  ;;
port-forward) port_forward "${@:2}" ;;
*) invalid ;;
esac
