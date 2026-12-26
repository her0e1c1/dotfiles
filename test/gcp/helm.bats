#!/usr/bin/env bats

# kubectl kustomize --enable-helm, which the kk alias runs, renders the charts of a kustomization with
# the helm that the launcher mounts. A local chart keeps the test off the network.

setup() {
  cd -- "$BATS_TEST_TMPDIR" || return
  mkdir -p charts/hello/templates
  printf 'apiVersion: v2\nname: hello\nversion: 0.1.0\n' >charts/hello/Chart.yaml
  echo 'greeting: from-chart' >charts/hello/values.yaml
  cat >charts/hello/templates/configmap.yaml <<'EOF'
apiVersion: v1
kind: ConfigMap
metadata:
  name: {{ .Release.Name }}
data:
  greeting: {{ .Values.greeting }}
EOF
  cat >kustomization.yaml <<'EOF'
helmGlobals:
  chartHome: charts
helmCharts:
  - name: hello
    releaseName: demo
    valuesInline:
      greeting: from-kustomization
EOF
}

@test "kubectl kustomize --enable-helm renders a chart with the values of the kustomization" {
  diff -u - <(kubectl kustomize --enable-helm .) <<'EOF'
apiVersion: v1
data:
  greeting: from-kustomization
kind: ConfigMap
metadata:
  name: demo
EOF
}
