import os
import sys
from pathlib import Path

import pytest

from ..support import PYTHON, ROOT, stub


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
    monkeypatch.chdir(tmp_path)
    (tmp_path / "container").symlink_to(ROOT / "container")
    monkeypatch.setenv("PYTHONPATH", str(ROOT / "src"), prepend=os.pathsep)
    stub(
        tmp_path / "run.sh",
        """#!/bin/sh
if [ "$1" = printenv ] && [ -n "${STUB_PROJECT+x}" ]; then
  export CLOUDSDK_CORE_PROJECT="$STUB_PROJECT"
fi
exec "$@"
""",
    )
    monkeypatch.setenv("PATH", str(tmp_path), prepend=os.pathsep)
    monkeypatch.setenv("CALLS", str(tmp_path / "calls"))


@pytest.fixture
def deletion(monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("STUB_PROJECT", "demo-project")
    monkeypatch.setenv("DELETE_ENABLED", "ON")
