import json
import os
import signal
import socket
import subprocess
import time
from pathlib import Path
from urllib.request import urlopen

import pytest

from gcp_cli.runner import PYTHON, ROOT, worker

BIN = ROOT.parent / "home/.local/bin"


def command(*args, ok=True, data=None, **env):
    result = subprocess.run(
        args,
        check=False,
        input=data,
        capture_output=True,
        text=True,
        env=os.environ | env,
        timeout=100,
    )
    assert (result.returncode == 0) == ok, (result.stdout, result.stderr)
    return result.stdout.strip() if ok else result.stderr


def launch(*args, **kwargs):
    return command(ROOT / "run.sh", *args, **kwargs)


def test_scratch_mounts_and_read_only_filesystem():
    mounts = launch("cat", "/proc/mounts")
    assert sorted(
        line.split()[1:3]
        for line in mounts.splitlines()
        if line.split()[1] in {"/config/gcloud", "/root/.kube"}
    ) == [["/config/gcloud", "tmpfs"], ["/root/.kube", "tmpfs"]]
    launch(
        "gcloud", "auth", "configure-docker", "asia-northeast1-docker.pkg.dev", "--quiet", ok=False
    )
    for directory in ["/tmp", "/root", "/root/.config"]:
        launch("touch", f"{directory}/key.json", ok=False)


def test_target_isolation(target_env):
    target_env.write_text(
        'GOOGLE_CLOUD_PROJECT="dev-project"\nCLUSTER_NAME=main\nGKE_LOCATION=us-west1-c\nCLOUDSDK_CORE_PROJECT=wrong\n'
    )
    other = target_env.with_name("batch.env")
    other.write_text("GOOGLE_CLOUD_PROJECT=dev-project\nCLUSTER_NAME=batch\n")
    keys = ["printenv", "CLOUDSDK_CORE_PROJECT", "KUBECONFIG", "CLUSTER_NAME"]
    assert (
        launch(*keys, GOOGLE_CLOUD_PROJECT="wrong", CLUSTER_NAME="wrong")
        == "dev-project\n/root/.kube/targets/dev\nmain"
    )
    assert launch(*keys, GCP_TARGET="batch") == "dev-project\n/root/.kube/targets/batch\nbatch"
    other.write_text("GOOGLE_CLOUD_PROJECT=prod-project\n")
    assert (
        launch("printenv", "CLOUDSDK_CORE_PROJECT", "KUBECONFIG", GCP_TARGET="batch")
        == "prod-project\n/root/.kube/targets/batch"
    )
    assert launch("printenv", "CLOUDSDK_CORE_PROJECT", CLOUDSDK_CORE_PROJECT="staging") == "staging"
    actual = launch(
        "env",
        GCP_TARGET="batch",
        CLUSTER_NAME="wrong",
        INSTANCE_NAME="wrong",
        BILLING_TABLE="wrong",
    )
    assert not any(k + "=" in actual for k in ("CLUSTER_NAME", "INSTANCE_NAME", "BILLING_TABLE"))
    other.write_text("")
    assert "GOOGLE_CLOUD_PROJECT is required" in launch(
        "true", GCP_TARGET="batch", GOOGLE_CLOUD_PROJECT="wrong", ok=False
    )


def test_no_target_ignores_saved_project_and_cluster():
    assert "gcp use" in launch("gcloud", "config", "get-value", "project", ok=False)
    assert "gcp use" in launch("kubectl", "config", "current-context", ok=False)
    launch("kubectl", "config", "set-context", "leftover", ok=False)
    assert (
        launch(
            "printenv",
            "CLOUDSDK_CORE_PROJECT",
            "CLOUDSDK_ACTIVE_CONFIG_NAME",
            CLOUDSDK_CORE_PROJECT="staging",
            CLOUDSDK_ACTIVE_CONFIG_NAME="other",
        )
        == "staging\nother"
    )


def test_delete_opt_in_only_from_selected_file(target_env, monkeypatch):
    monkeypatch.setenv("DELETE_ENABLED", "ON")
    result = worker("delete", "project", check=False, stderr=subprocess.PIPE)
    assert (
        result.returncode
        and "DELETE_ENABLED=ON" in result.stderr
        and "gcp target edit dev" in result.stderr
    )
    target_env.write_text("GOOGLE_CLOUD_PROJECT=sample-project\nDELETE_ENABLED=ON\n")
    monkeypatch.setenv("DELETE_ENABLED", "OFF")
    result = worker("delete", "project", check=False, stderr=subprocess.PIPE)
    assert result.returncode and "No active account" in result.stderr


def test_cli_tools_offline_with_spaces_and_stdin(tmp_path, monkeypatch, target_env):
    (Path.home() / "dotfiles").symlink_to(ROOT.parent, target_is_directory=True)
    work = tmp_path / "gcloud smoke"
    work.mkdir()
    monkeypatch.chdir(work)
    Path(".env").write_text("COMPOSE_PROJECT_NAME=wrong\nCOMPOSE_FILE=missing.yaml\n")
    flags = Path("my flags.yaml")
    flags.write_text("--project: file-project\n")
    project = [BIN / "gcloud", "config", "get-value", "core/project"]
    assert command(*project, COMPOSE_PROJECT_NAME="other") == "sample-project"
    for path in (flags, flags.resolve()):
        assert command(*project, f"--flags-file={path}") == "file-project"
    assert (
        command(*project, "--flags-file=/dev/stdin", data="--project: pipe-project\n")
        == "pipe-project"
    )
    command(BIN / "gcloud", "version")
    command(BIN / "bq", "version")
    command(BIN / "kubectl", "version", "--client", KUBECONFIG="")
    command(BIN / "k9s", "version")
    launch("gke-gcloud-auth-plugin", "--version")
    Path("my config.yaml").write_text(
        "apiVersion: v1\nkind: ConfigMap\nmetadata: {name: smoke-config}\n"
    )
    assert (
        command(
            BIN / "kubectl",
            "label",
            "--local",
            "-f",
            "my config.yaml",
            "smoke=yes",
            "-o",
            "jsonpath={.metadata.labels.smoke}",
        )
        == "yes"
    )
    launch("sh", "-ec", "kubectl config set-context smoke; kubectl config use-context smoke")


def test_mysql_image_has_both_tools(target_env, scratch):
    target_env.write_text(
        "GOOGLE_CLOUD_PROJECT=sample-project\nDEFAULT_LOCATION=us-central1\nINSTANCE_NAME=demo\n"
    )
    config = json.loads(command(ROOT / "sql.sh", "config", "--format", "json"))
    command(
        scratch,
        "run",
        "--rm",
        "--network",
        "none",
        config["services"]["mysql"]["image"],
        "sh",
        "-ec",
        "mysql --version && mysqlsh --version",
    )


def test_kustomize_renders_helm_values():
    chart = Path("charts/hello")
    (chart / "templates").mkdir(parents=True)
    (chart / "Chart.yaml").write_text("apiVersion: v2\nname: hello\nversion: 0.1.0\n")
    (chart / "values.yaml").write_text("greeting: from-chart\n")
    (chart / "templates/configmap.yaml").write_text("""apiVersion: v1
kind: ConfigMap
metadata:
  name: {{ .Release.Name }}
data:
  greeting: {{ .Values.greeting }}
""")
    Path("kustomization.yaml").write_text("""helmGlobals:
  chartHome: charts
helmCharts:
  - name: hello
    releaseName: demo
    valuesInline:
      greeting: from-kustomization
""")
    assert (
        launch("kubectl", "kustomize", "--enable-helm", ".")
        == """apiVersion: v1
data:
  greeting: from-kustomization
kind: ConfigMap
metadata:
  name: demo"""
    )


def wait_for(check):
    for _ in range(90):
        if value := check():
            return value
        time.sleep(0.25)
    pytest.fail("Docker timed out")


@pytest.mark.parametrize("stop", [signal.SIGTERM, signal.SIGHUP])
def test_signal_stops_container(scratch, stop):
    def containers():
        return command(
            scratch,
            "ps",
            "-q",
            "--filter",
            "label=com.docker.compose.project=" + os.environ["TEST_PROJECT"],
        )

    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = str(sock.getsockname()[1])

    def reachable():
        try:
            with urlopen(f"http://127.0.0.1:{port}/", timeout=1) as response:
                return response.status == 200
        except OSError:
            return False

    proc = subprocess.Popen(
        [
            ROOT / "run.sh",
            "--publish",
            port,
            PYTHON,
            "-m",
            "http.server",
            port,
            "--bind",
            "0.0.0.0",
        ],
        stdin=subprocess.DEVNULL,
        start_new_session=True,
    )
    try:
        wait_for(reachable)
        launch("true")
        assert reachable()
        assert command(scratch, "port", containers()) == f"{port}/tcp -> 127.0.0.1:{port}"
        os.killpg(proc.pid, stop)
        proc.wait(timeout=20)
        wait_for(lambda: not containers())
        assert not reachable()
    finally:
        if ids := containers():
            command(scratch, "rm", "-f", *ids.split())
        if proc.poll() is None:
            proc.kill()
            proc.wait()
