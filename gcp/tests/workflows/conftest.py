import os

import pytest

from ..support import stub


@pytest.fixture(autouse=True)
def commands(tmp_path, monkeypatch, mock_cloud):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setenv("HOME", str(tmp_path))
    stub(
        tmp_path / "cloud",
        """#!/bin/sh
set -eu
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
