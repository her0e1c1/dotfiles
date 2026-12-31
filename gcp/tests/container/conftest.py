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
    monkeypatch.setenv("HOME", str(tmp_path))
    directory = Path.home() / ".config/gcp"
    directory.mkdir(parents=True)
    (directory / "dev.env").write_text("GOOGLE_CLOUD_PROJECT=demo-project\n")
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.delenv("KUBECONFIG", raising=False)
    monkeypatch.setenv("STUB_DIR", str(tmp_path))
    monkeypatch.setenv("PYTHONPATH", str(ROOT / "src"), prepend=os.pathsep)
    stub(
        tmp_path / "docker",
        """#!/bin/sh
set -eu
cd "$STUB_DIR"
if [ "$8" = config ]; then exit 0; fi
while [ "$1" != gcloud ]; do shift; done
shift
export CLOUDSDK_CORE_PROJECT="${STUB_PROJECT-}" DELETE_ENABLED="${STUB_ENABLED-}"
export LOCATION="${STUB_LOCATION-}"
export CLUSTER_NAME="${STUB_CLUSTER_NAME-}"
export INSTANCE_NAME="${STUB_INSTANCE_NAME-}"
export BILLING_TABLE="${STUB_BILLING_TABLE-}"
exec "$@"
""",
    )
    monkeypatch.setenv("PATH", str(tmp_path), prepend=os.pathsep)
    monkeypatch.setenv("CALLS", str(tmp_path / "calls"))


@pytest.fixture
def deletion(monkeypatch, commands):
    for name in ("prod", "staging", "stg", "foo-dev"):
        (Path.home() / f".config/gcp/{name}.env").write_text(
            "GOOGLE_CLOUD_PROJECT=demo-project\n"
        )
    monkeypatch.setenv("STUB_PROJECT", "demo-project")
    monkeypatch.setenv("STUB_ENABLED", "ON")
