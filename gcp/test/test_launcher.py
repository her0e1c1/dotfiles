import json
import os
import pty
import subprocess
import sys
from pathlib import Path

import pytest

from gcp_cli.runner import ROOT


@pytest.fixture
def docker(tmp_path, monkeypatch):
    executable = tmp_path / "docker"
    executable.write_text(
        f"""#!{sys.executable}
import json, os, sys
from pathlib import Path
Path(os.environ["RECORD"]).write_text(json.dumps([sys.argv[1:], os.environ.get("CLOUDSDK_CORE_PROJECT")]))
"""
    )
    executable.chmod(0o700)
    record = tmp_path / "calls.json"
    monkeypatch.setenv("PATH", f"{tmp_path}:{os.environ['PATH']}")
    monkeypatch.setenv("RECORD", str(record))
    return record


def launch(*args, check=False, **kwargs):
    return subprocess.run([ROOT / "run.sh", *args], check=check, text=True, **kwargs)


@pytest.mark.parametrize("tool", ["gcloud", "kubectl", "k9s"])
def test_reject_host_kubeconfig(docker, monkeypatch, tool):
    monkeypatch.setenv("KUBECONFIG", "/work/invalid.yaml")
    result = launch(tool, "version", capture_output=True)
    assert result.returncode == 2 and "KUBECONFIG=/work/invalid.yaml" in result.stderr
    assert "--kubeconfig" in result.stderr and not docker.exists()


def test_missing_target_stops_before_docker(monkeypatch, docker):
    monkeypatch.setenv("GCP_TARGET", "missing")
    result = launch("gcloud", "version", capture_output=True)
    assert result.returncode == 2 and "gcp target add missing" in result.stderr
    assert not docker.exists()


@pytest.mark.parametrize("target", ["", "missing", "dev"])
@pytest.mark.parametrize("args", [("login",), ("application-default", "login"), ("list",)])
def test_sign_in_ignores_target_and_shows_image_pulls(
    target_env, docker, monkeypatch, target, args
):
    monkeypatch.setenv("GCP_TARGET", target)
    launch("gcloud", "auth", *args, check=True)
    params, project = json.loads(docker.read_text())
    assert params[params.index("--env-file") + 1] == "/dev/null"
    assert project is None
    assert ("-q" in params) == (args == ("list",))


@pytest.mark.parametrize("redirect", [None, "stdin", "stdout", "stderr"])
def test_all_three_streams_must_be_a_terminal(redirect, docker):
    master, terminal = pty.openpty()
    try:
        streams = dict.fromkeys(("stdin", "stdout", "stderr"), terminal)
        if redirect:
            streams[redirect] = subprocess.PIPE
        launch("kubectl", "version", check=True, **streams)
        assert ("-T" in json.loads(docker.read_text())[0]) == bool(redirect)
    finally:
        os.close(master)
        os.close(terminal)


def test_publish_only_on_request_and_on_loopback(docker):
    launch("--publish", "8080", "kubectl", "version", capture_output=True, check=True)
    params, _ = json.loads(docker.read_text())
    assert params[params.index("-p", params.index("run")) + 1] == "127.0.0.1:8080:8080"
    launch("kubectl", "version", capture_output=True, check=True)
    params, _ = json.loads(docker.read_text())
    assert params[params.index("run") :] == [
        "run",
        "--rm",
        "-q",
        "-T",
        "-v",
        f"{Path.cwd()}:{Path.cwd()}",
        "-w",
        str(Path.cwd()),
        "gcloud",
        "kubectl",
        "version",
    ]


def test_port_forward_uses_the_requested_context_and_namespace(cli, monkeypatch):
    called = []
    monkeypatch.setattr(os, "execv", lambda program, args: called.append((program, args)))
    cli("port-forward", "-n", "staging", "--context=gke_demo", "svc/web", "8080:80")
    path, args = called[0]
    assert path == ROOT / "run.sh"
    assert args[1:] == [
        "--publish",
        "8080",
        "kubectl",
        "port-forward",
        "--address",
        "0.0.0.0",
        "--namespace",
        "staging",
        "--context",
        "gke_demo",
        "svc/web",
        "8080:80",
    ]
