import os
import shutil
from pathlib import Path

import pytest

from ..support import BIN, CLOUD, ROOT, run, stub


@pytest.fixture
def scratch_docker(monkeypatch):
    monkeypatch.delenv("GCP_SMOKE", raising=False)
    monkeypatch.setenv("PATH", str(ROOT / ".venv/bin"), prepend=os.pathsep)
    monkeypatch.setenv("PATH", str(ROOT / "tests/bin"), prepend=os.pathsep)


@pytest.fixture
def gcloud_container(scratch_docker, tmp_path):
    container = run(
        "docker",
        "compose",
        "-f",
        str(ROOT / "compose.yaml"),
        "run",
        "--rm",
        "-d",
        "-q",
        "-T",
        "-v",
        f"{tmp_path}:/work:ro",
        "-w",
        "/work",
        "gcloud",
        "sleep",
        "infinity",
        separate=True,
    ).stdout
    try:
        yield ["docker", "exec", container]
    finally:
        run("docker", "rm", "-f", container)


@pytest.fixture
def cli(tmp_path, monkeypatch):
    shutil.copytree(
        ROOT / "src", tmp_path / "src", ignore=shutil.ignore_patterns("__pycache__")
    )
    (tmp_path / "bin").mkdir()
    shutil.copy2(CLOUD, tmp_path / "bin")
    shutil.copy2(ROOT / "compose.yaml", tmp_path)
    monkeypatch.setenv("REAL_DOCKER", shutil.which("docker"))
    (tmp_path / "cloud-bin").mkdir()
    shutil.copy2(ROOT / ".env.example", tmp_path)
    (tmp_path / ".venv").symlink_to(ROOT / ".venv")
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    (Path.home() / "dotfiles").mkdir(parents=True)
    (Path.home() / "dotfiles/gcp").symlink_to(tmp_path)
    for directory in (
        BIN,
        ROOT / ".venv/bin",
        tmp_path / "bin",
        tmp_path / "cloud-bin",
    ):
        monkeypatch.setenv("PATH", str(directory), prepend=os.pathsep)
    monkeypatch.chdir(tmp_path)
    stub(
        tmp_path / "cloud-bin/docker",
        r"""#!/usr/bin/env python3
import json
import os
import subprocess
import sys
from pathlib import Path

root = Path(__file__).resolve().parents[1]
args = sys.argv[1:]
docker = os.environ["REAL_DOCKER"]
if args[:3] == ["compose", "-p", "gcp"] and args[7:8] == ["config"]:
    os.execv(docker, sys.argv)
if not os.getenv("STUB_CLOUD") or args[:3] != ["compose", "-p", "gcp"]:
    local = root / "bin/docker"
    if local.exists():
        os.execv(local, sys.argv)
    assert "config" in args
    os.execv(docker, sys.argv)
(root / "docker-pwd").write_text(os.environ["PWD"])
(root / "compose-args").write_text("\n".join(args))
command = args[args.index("gcloud") + 1:]
if command == ["printenv", "-0"]:
    config = subprocess.check_output([docker, *args[:7], "config", "--format", "json"])
    env = json.loads(config)["services"]["gcloud"]["environment"]
    os.environ.update({key: value for key, value in env.items() if key in ("CLOUDSDK_CORE_PROJECT", "LOCATION", "BILLING_TABLE") and value})
os.execv(root / "cloud", ["cloud", *command])
""",
    )
    return tmp_path


@pytest.fixture
def stub_cloud(cli, monkeypatch):
    monkeypatch.setenv("STUB_CLOUD", "1")


@pytest.fixture
def deletion(monkeypatch, tmp_path, stub_cloud):
    for key in ("CLOUDSDK_CORE_PROJECT", "CLOUDSDK_ACTIVE_CONFIG_NAME", "KUBECONFIG"):
        monkeypatch.delenv(key, raising=False)
    monkeypatch.setenv("PATH", str(tmp_path), prepend=os.pathsep)
    monkeypatch.setenv("CALLS", str(tmp_path / "calls"))
    stub(
        tmp_path / "cloud",
        r"""#!/bin/sh
if [ "$1" = printenv ]; then
  printf 'CLOUDSDK_CORE_PROJECT=%s\0DELETE_ENABLED=%s\0' "${STUB_PROJECT-}" "${STUB_ENABLED-}"
  exit
fi
exec "$@"
""",
    )
    directory = Path.home() / ".config/gcp"
    directory.mkdir(parents=True)
    for name in ("prod", "staging", "stg", "dev", "foo-dev"):
        (directory / f"{name}.env").write_text(
            "GOOGLE_CLOUD_PROJECT=demo-project\nDELETE_ENABLED=ON\n"
        )
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("STUB_PROJECT", "demo-project")
    monkeypatch.setenv("STUB_ENABLED", "ON")
