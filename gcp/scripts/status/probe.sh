#!/usr/bin/env bash
set -euo pipefail

echo "account=$(gcloud auth list --filter=status:ACTIVE --format='value(account)')"
if [[ -s $GOOGLE_APPLICATION_CREDENTIALS ]]; then echo adc=yes; else echo adc=no; fi
if [[ -n ${1:-} ]]; then
  echo "context=$(KUBECONFIG=$HOME/.kube/targets/$1 kubectl config current-context 2>/dev/null || true)"
fi
