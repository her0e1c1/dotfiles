import os
import subprocess
from pathlib import Path
from unittest.mock import Mock

import pytest
from typer.testing import CliRunner


@pytest.fixture(autouse=True)
def isolated(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    home = tmp_path / "home"
    home.mkdir()
    monkeypatch.setenv("DOCKER_CONFIG", os.getenv("DOCKER_CONFIG", str(Path.home() / ".docker")))
    monkeypatch.setenv("HOME", str(home))
    monkeypatch.setenv("TERM", "dumb")
    for key in list(os.environ):
        if key.startswith(("CLOUDSDK_", "COMPOSE_", "MYSQL_", "GOOGLE_", "FZF_")) or key in {
            "GCP_TARGET",
            "KUBECONFIG",
            "DEFAULT_LOCATION",
            "BILLING_TABLE",
            "INSTANCE_NAME",
            "DELETE_ENABLED",
            "CLUSTER_NAME",
            "GKE_LOCATION",
        }:
            monkeypatch.delenv(key)
    blocked = tmp_path / "blocked"
    blocked.mkdir()
    for command in (
        "docker",
        "gcloud",
        "kubectl",
        "bq",
        "k9s",
        "mysql",
        "mysqlsh",
        "curl",
        "vi",
        "fzf",
    ):
        stub = blocked / command
        stub.write_text('#!/bin/sh\necho "Unexpected call to $0" >&2\nexit 99\n')
        stub.chmod(0o700)
    monkeypatch.setenv("PATH", f"{blocked}:{os.environ['PATH']}")


@pytest.fixture
def cli():
    from gcp_cli.cli import app

    def call(*args, code=0, **kwargs):
        result = CliRunner().invoke(app, list(args), catch_exceptions=False, **kwargs)
        assert result.exit_code == code, result.output
        return result

    return call


@pytest.fixture
def target_env(monkeypatch):
    path = Path.home() / ".config/gcp/dev.env"
    path.parent.mkdir(parents=True)
    path.write_text("GOOGLE_CLOUD_PROJECT=sample-project\n")
    monkeypatch.setenv("GCP_TARGET", "dev")
    return path


@pytest.fixture
def commands(monkeypatch):
    proc = Mock(return_value=subprocess.CompletedProcess([], 0, ""))
    monkeypatch.setattr(subprocess, "run", proc)
    return proc


def pytest_collection_modifyitems(items):
    docker_tests = Path(__file__).parent / "docker"
    for item in items:
        if item.path.is_relative_to(docker_tests):
            item.add_marker(pytest.mark.docker)
