import os
from pathlib import Path

import pytest

from ..support import run


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", f"{tmp_path}/home")
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/gcloud")
    monkeypatch.setenv(
        "GOOGLE_APPLICATION_CREDENTIALS",
        f"{os.environ['CLOUDSDK_CONFIG']}/application_default_credentials.json",
    )
    (Path.home() / ".kube/targets").mkdir(parents=True, exist_ok=True)
    Path(os.environ["CLOUDSDK_CONFIG"]).mkdir(parents=True, exist_ok=True)


def test_with_nobody_signed_in_the_probe_finds_no_account_no_credentials_and_no_context():
    run("gcloud", "config", "set", "account", "someone@example.com")
    result = run("bash", "container/status.sh", "foo-dev", separate=True)
    assert result.stdout == "account=\nadc=no\ncontext="


def test_the_probe_reads_the_credentials_file_and_the_current_context_of_the_target_only():
    Path(os.environ["GOOGLE_APPLICATION_CREDENTIALS"]).write_text("{}\n")
    run(
        "kubectl",
        "config",
        "set-context",
        "dev-context",
        KUBECONFIG=f"{Path.home()}/.kube/targets/foo-dev",
    )
    run(
        "kubectl",
        "config",
        "use-context",
        "dev-context",
        KUBECONFIG=f"{Path.home()}/.kube/targets/foo-dev",
    )
    run(
        "kubectl",
        "config",
        "set-context",
        "prod-context",
        KUBECONFIG=f"{Path.home()}/.kube/targets/foo-prod",
    )
    run(
        "kubectl",
        "config",
        "use-context",
        "prod-context",
        KUBECONFIG=f"{Path.home()}/.kube/targets/foo-prod",
    )
    result = run("bash", "container/status.sh", "foo-dev", separate=True)
    assert result.stdout == "account=\nadc=yes\ncontext=dev-context"
    result = run("bash", "container/status.sh", "", separate=True)
    assert result.stdout == "account=\nadc=yes"
