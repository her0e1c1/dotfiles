import os
import shutil
from pathlib import Path

import pytest

from gcp_cli import compose

from .support import ROOT


@pytest.fixture(autouse=True)
def isolate(monkeypatch):
    monkeypatch.chdir(ROOT)
    for name in (
        "GCP_TARGET",
        "CLOUDSDK_CORE_PROJECT",
        "CLOUDSDK_ACTIVE_CONFIG_NAME",
        "KUBECONFIG",
    ):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setenv(
        "DOCKER_CONFIG", os.environ.get("DOCKER_CONFIG") or str(Path.home() / ".docker")
    )


@pytest.fixture
def mock_cloud(tmp_path, monkeypatch):
    shutil.copytree(
        ROOT / "src", tmp_path / "src", ignore=shutil.ignore_patterns("__pycache__")
    )
    (tmp_path / "bin").mkdir()
    (tmp_path / "bin/gcloud.sh").symlink_to("../cloud")
    monkeypatch.setattr(compose, "ROOT", tmp_path)
    monkeypatch.setenv("PYTHONPATH", str(tmp_path / "src"), prepend=os.pathsep)
