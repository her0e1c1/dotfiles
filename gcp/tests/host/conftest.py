import os
import shutil

import pytest

from ..support import ROOT


@pytest.fixture
def scratch_docker(monkeypatch):
    monkeypatch.setenv("PATH", str(ROOT / "tests/bin"), prepend=os.pathsep)


@pytest.fixture
def cli(tmp_path, monkeypatch):
    for name in ("lib", "src", "container"):
        shutil.copytree(
            ROOT / name, tmp_path / name, ignore=shutil.ignore_patterns("__pycache__")
        )
    for name in ("cli.sh", ".env.example"):
        shutil.copy2(ROOT / name, tmp_path)
    (tmp_path / ".venv").symlink_to(ROOT / ".venv")
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    monkeypatch.setenv("PATH", str(ROOT / ".venv/bin"), prepend=os.pathsep)
    monkeypatch.setenv("PATH", str(tmp_path / "bin"), prepend=os.pathsep)
    monkeypatch.chdir(tmp_path)
    return tmp_path
