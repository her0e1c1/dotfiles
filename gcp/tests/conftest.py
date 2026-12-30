import os
from pathlib import Path

import pytest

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
