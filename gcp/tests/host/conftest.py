import os
import shutil
from pathlib import Path

import pytest

from ..support import BIN, ROOT, stub


@pytest.fixture
def cli(tmp_path, monkeypatch, mock_cloud):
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
        r"""#!/bin/sh
set -eu
if [ "${1-}" = compose ] && [ "${3-}" = gcp ] && [ "${8-}" = config ]; then
  exec "$REAL_DOCKER" "$@"
fi
mock="${0%/*}/../bin/docker"
if [ -x "$mock" ]; then exec "$mock" "$@"; fi
if [ "${1-}" = compose ] && { [ "${6-}" = config ] || [ "${8-}" = config ]; }; then
  exec "$REAL_DOCKER" "$@"
fi
exit 99
""",
    )
    return tmp_path


@pytest.fixture
def deletion(monkeypatch, tmp_path, cli):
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
