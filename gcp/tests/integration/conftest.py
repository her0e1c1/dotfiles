import os

import pytest

from ..support import ROOT


@pytest.fixture(autouse=True)
def scratch_docker(isolate, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.delenv("GCP_SMOKE", raising=False)
    monkeypatch.setenv("PATH", str(ROOT / ".venv/bin"), prepend=os.pathsep)
    monkeypatch.setenv("PATH", str(ROOT / "tests/bin"), prepend=os.pathsep)
