#!/usr/bin/env bash
# Print, one key=value line each, what the container reads for status.sh on the host: the active
# account, whether application default credentials exist, and the current context of the kubeconfig
# of the target named in $1. It reads local files only, so it never signs in or calls an API.
set -euo pipefail

# Nobody signed in prints nothing here, and a warning on stderr.
echo "account=$(gcloud auth list --filter=status:ACTIVE --format='value(account)')"
if [[ -s $GOOGLE_APPLICATION_CREDENTIALS ]]; then echo adc=yes; else echo adc=no; fi
# The launcher keeps the kubeconfig of each target here. A missing file or context prints nothing.
if [[ -n ${1:-} ]]; then
  echo "context=$(KUBECONFIG=$HOME/.kube/targets/$1 kubectl config current-context 2>/dev/null || true)"
fi
