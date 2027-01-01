from pathlib import Path

from tests.support import run

from .base import SmokeCase


class Image(SmokeCase):
    def test_kubectl_kustomize_enable_helm_renders_a_chart_with_the_values_of_the_kustomization(
        self,
    ):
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
            run(
                self.bin / "kubectl", "kustomize", "--enable-helm", ".", separate=True
            ).stdout
            == r"""apiVersion: v1
data:
  greeting: from-kustomization
kind: ConfigMap
metadata:
  name: demo"""
        )

    def test_a_command_that_saves_to_the_container_s_home_fails(self):
        run(
            self.bin / "gcloud",
            "auth",
            "configure-docker",
            "asia-northeast1-docker.pkg.dev",
            "--quiet",
            code=1,
        )

    def test_a_save_outside_the_mounted_directories_fails(self):
        for directory in ["/tmp", "/root", "/root/.config"]:
            run(self.bin / "gcloud.sh", "touch", f"{directory}/key.json", code=1)

    def test_the_tests_run_with_scratch_space_in_place_of_the_sign_in_and_kubeconfig(
        self,
    ):
        result = run(self.bin / "gcloud.sh", "cat", "/proc/mounts", separate=True)
        mounts = {
            fields[1]: fields[2]
            for fields in map(str.split, result.stdout.splitlines())
        }
        assert mounts["/config/gcloud"] == mounts["/root/.kube"] == "tmpfs"
