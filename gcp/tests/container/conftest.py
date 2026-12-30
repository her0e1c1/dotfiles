import os
import sys
from pathlib import Path

import pytest

from ..support import PYTHON


@pytest.fixture(scope="session", autouse=True)
def scratch_mounts():
    if sys.executable != PYTHON:
        pytest.skip("requires the isolated gcloud container")
    mounts = {
        fields[1]: fields[2]
        for fields in map(str.split, Path("/proc/mounts").read_text().splitlines())
    }
    assert mounts["/config/gcloud"] == mounts["/root/.kube"] == "tmpfs"


@pytest.fixture(autouse=True)
def commands(tmp_path, monkeypatch):
    monkeypatch.setenv("PATH", str(tmp_path), prepend=os.pathsep)
    monkeypatch.setenv("CALLS", str(tmp_path / "calls"))


@pytest.fixture
def deletion(monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "demo-project")
    monkeypatch.setenv("DELETE_ENABLED", "ON")
