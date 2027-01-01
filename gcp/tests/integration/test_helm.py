from pathlib import Path

from ..support import BIN, run


def test_kubectl_kustomize_enable_helm_renders_a_chart_with_the_values_of_the_kustomization():
    Path("charts/hello/templates").mkdir(parents=True, exist_ok=True)
    Path("charts/hello/Chart.yaml").write_text(
        "apiVersion: v2\nname: hello\nversion: 0.1.0\n"
    )
    Path("charts/hello/values.yaml").write_text("greeting: from-chart\n")
    Path("charts/hello/templates/configmap.yaml").write_text(r"""apiVersion: v1
kind: ConfigMap
metadata:
  name: {{ .Release.Name }}
data:
  greeting: {{ .Values.greeting }}
""")
    Path("kustomization.yaml").write_text(r"""helmGlobals:
  chartHome: charts
helmCharts:
  - name: hello
    releaseName: demo
    valuesInline:
      greeting: from-kustomization
""")
    assert (
        run(BIN / "kubectl", "kustomize", "--enable-helm", ".", separate=True).stdout
        == r"""apiVersion: v1
data:
  greeting: from-kustomization
kind: ConfigMap
metadata:
  name: demo"""
    )
