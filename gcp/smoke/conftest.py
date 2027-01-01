import json
import os
import shutil
from pathlib import Path

import pytest

from gcp_cli import compose
from tests.support import ROOT, run


@pytest.fixture(scope="session")
def isolated_config() -> str:
    config = json.loads(
        run(
            "docker",
            "compose",
            "--env-file",
            "/dev/null",
            "-f",
            ROOT / "compose.yaml",
            "config",
            "--no-interpolate",
            "--no-normalize",
            "--format",
            "json",
            separate=True,
        ).stdout
    )
    mounts = config["services"]["gcloud"]["volumes"]
    for mount in mounts:
        if mount["type"] == "volume":
            assert mount["source"] in {"gcloud_config", "kube_config"}
            mount.pop("source")
            mount.pop("volume", None)
            mount["type"] = "tmpfs"
    del config["volumes"]
    return json.dumps(config)


@pytest.fixture(autouse=True)
def root(tmp_path, monkeypatch, isolated_config):
    docker = shutil.which("docker")
    assert docker, "Smoke tests require Docker"
    monkeypatch.setenv("REAL_DOCKER", docker)
    if "DOCKER_CONFIG" not in os.environ:
        monkeypatch.setenv("DOCKER_CONFIG", str(Path.home() / ".docker"))
    for key in (
        "GCP_TARGET",
        "CLOUDSDK_CORE_PROJECT",
        "CLOUDSDK_ACTIVE_CONFIG_NAME",
        "KUBECONFIG",
    ):
        monkeypatch.delenv(key, raising=False)
    home = tmp_path.resolve()
    root = home / "dotfiles/gcp"
    root.mkdir(parents=True)
    monkeypatch.chdir(root)
    monkeypatch.setattr(compose, "ROOT", root)
    shutil.copytree(ROOT / "bin", "bin", symlinks=True)
    shutil.copytree(ROOT / "src", "src", ignore=shutil.ignore_patterns("__pycache__"))
    shutil.copy2(ROOT / ".env.example", ".")
    Path(".venv").symlink_to(ROOT / ".venv")
    monkeypatch.setenv("HOME", str(home))
    for directory in (ROOT / ".venv/bin", root / "bin"):
        monkeypatch.setenv("PATH", str(directory), prepend=os.pathsep)
    Path("compose.yaml").write_text(isolated_config)
    return root
