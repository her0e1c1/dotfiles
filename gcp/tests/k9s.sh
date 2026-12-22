#!/usr/bin/env bash
# Run in the CLI image. Use kubectl's real context lookup without a live Kubernetes API.
set -euo pipefail

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export KUBECONFIG="$tmp/config"
export CLOUDSDK_CORE_PROJECT=demo-project GKE_LOCATION=asia-northeast1-a CLUSTER_NAME=demo-cluster
export PATH="$tmp:$PATH"
cat >"$tmp/k9s" <<'SCRIPT'
#!/usr/bin/env bash
echo "$*" >"$KUBECONFIG.args"
SCRIPT
chmod +x "$tmp/k9s"
kubectl config set-context other
kubectl config use-context other
if bash scripts/gke/k9s.sh 2>"$tmp/message"; then
  exit 1
fi
grep -Fq 'mise run gke' "$tmp/message"
[[ ! -f $KUBECONFIG.args ]]

context=gke_demo-project_asia-northeast1-a_demo-cluster
kubectl config set-context "$context"
bash scripts/gke/k9s.sh 2>"$tmp/message"
grep -Fq 'demo-project/asia-northeast1-a/demo-cluster' "$tmp/message"
grep -Fxq -- "--context $context" "$KUBECONFIG.args"
[[ $(kubectl config current-context) == other ]]
echo "k9s required the configured context and left the shared current context unchanged."
