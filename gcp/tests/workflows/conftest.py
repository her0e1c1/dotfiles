import os
from pathlib import Path

import pytest

from ..support import ROOT, stub


@pytest.fixture(autouse=True)
def commands(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setenv("HOME", str(tmp_path))
    directory = Path.home() / ".config/gcp"
    directory.mkdir(parents=True)
    (directory / "dev.env").write_text("GOOGLE_CLOUD_PROJECT=demo-project\n")
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("PYTHONPATH", str(ROOT / "src"), prepend=os.pathsep)
    stub(
        tmp_path / "docker",
        """#!/bin/sh
set -eu
if [ "$8" = config ]; then exit 0; fi
while [ "$1" != gcloud ]; do shift; done
shift
export CLOUDSDK_CORE_PROJECT="${STUB_PROJECT-}"
export LOCATION="${STUB_LOCATION-}"
export CLUSTER_NAME="${STUB_CLUSTER_NAME-}"
export INSTANCE_NAME="${STUB_INSTANCE_NAME-}"
export BILLING_TABLE="${STUB_BILLING_TABLE-}"
if [ "$*" = "printenv -0" ]; then exec env -0; fi
if [ "$1" = mv ] && [ "$2" = -fT ]; then
  exec "$python" -c 'import os, sys; os.replace(sys.argv[1], sys.argv[2])' "$3" "$4"
fi
exec "$@"
""",
    )
    monkeypatch.setenv("PATH", str(tmp_path), prepend=os.pathsep)
    monkeypatch.setenv("CALLS", str(tmp_path / "calls"))
