import os
import shutil
import subprocess
from pathlib import Path
from uuid import uuid4

import pytest

DOCKER = shutil.which("docker")


@pytest.fixture(autouse=True)
def scratch(isolated, monkeypatch):
    if DOCKER is None:
        pytest.fail("Install Docker to run integration tests.")
    monkeypatch.setenv("TEST_DOCKER", DOCKER)
    project = "gcp-test-" + uuid4().hex
    monkeypatch.setenv("TEST_PROJECT", project)
    monkeypatch.setenv("PATH", f"{Path(__file__).parent}/bin:{os.environ['PATH']}")
    yield DOCKER
    subprocess.run([DOCKER, "network", "rm", "--force", project + "_default"], check=True)
