#!/usr/bin/env bash
set -euo pipefail

usage() {
  case $1 in
  login)
    echo 'Usage: gcp login [--adc | --adc-only]'
    echo 'Sign in to the gcloud CLI shared by all targets.'
    echo 'Use --adc to sign in and then set application default credentials for the Cloud SQL proxy.'
    echo 'Use --adc-only to set just the application default credentials.'
    ;;
  reset)
    echo 'Usage: gcp auth reset'
    echo 'Delete the credentials shared by all targets. Exit CLI sessions and run gcp sql down for each active target first.'
    ;;
  *) printf '%s\n' 'Usage: gcp auth <command>' '' 'Commands:' '  reset  Delete the shared gcloud, application and Kubernetes credentials' ;;
  esac
}

login() {
  if [[ $# -gt 1 || ($# == 1 && $1 != --adc && $1 != --adc-only) ]]; then
    usage login >&2
    exit 2
  fi
  if [[ ${1:-} != --adc-only ]]; then
    ./run.sh gcloud auth login --no-launch-browser
  fi
  if (($#)); then
    exec ./run.sh gcloud auth application-default login --no-launch-browser
  fi
}

reset_credentials() {
  local users
  users=$(docker ps --all --quiet --filter volume=gcloud_config --filter volume=kube_config)
  if [[ -n $users ]]; then
    echo "Credentials are in use. Exit CLI sessions and run 'gcp sql down' for each active target." >&2
    exit 1
  fi
  exec docker compose -p gcp -f compose.yaml down -v
}

action=$1
shift
if [[ $action == auth && ${1:-} == reset ]]; then
  action=reset
  shift
fi
for arg; do
  if [[ $arg == -h || $arg == --help ]]; then
    usage "$action"
    exit 0
  fi
done
case $action in
login) login "$@" ;;
auth | reset)
  if (($#)); then
    usage "$action" >&2
    exit 2
  fi
  if [[ $action == reset ]]; then
    reset_credentials
  else
    usage auth
  fi
  ;;
*) exit 2 ;;
esac
