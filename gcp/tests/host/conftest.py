import os
import shutil
from pathlib import Path

import pytest

from ..support import BIN, ROOT, stub


@pytest.fixture
def cli(tmp_path, monkeypatch, mock_cloud):
    shutil.copy2(Path(__file__).with_name("target_config.py"), tmp_path / "src/gcp_cli")
    shutil.copy2(ROOT / ".env.example", tmp_path)
    (tmp_path / ".venv").symlink_to(ROOT / ".venv")
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    (Path.home() / "dotfiles").mkdir(parents=True)
    (Path.home() / "dotfiles/gcp").symlink_to(tmp_path)
    for directory in (BIN, ROOT / ".venv/bin", tmp_path / "bin"):
        monkeypatch.setenv("PATH", str(directory), prepend=os.pathsep)
    monkeypatch.chdir(tmp_path)
    stub(
        tmp_path / "bin/docker",
        '#!/bin/sh\ntouch "$HOME/unexpected-service-call"\nexit 99\n',
    )
    yield tmp_path
    assert not (tmp_path / "home/unexpected-service-call").exists()


@pytest.fixture
def service_status(cli, monkeypatch):
    monkeypatch.delenv("SERVICE_ERROR", raising=False)
    stub(
        cli / "bin/docker",
        r"""#!/bin/sh
if [ -n "$SERVICE_ERROR" ]; then
  echo "$SERVICE_ERROR" >&2
  exit 1
fi
printf '%s %s\n' $SERVICES
""",
    )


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
