import pytest

from gcp_cli.commands import status

from ..support import run


@pytest.fixture(autouse=True)
def prepare(gcloud_container, monkeypatch):
    monkeypatch.setattr(status, "cloud", lambda *args: [*gcloud_container, *args])


def test_with_nobody_signed_in_the_probe_finds_no_account_no_credentials_and_no_context(
    gcloud_container,
):
    run(*gcloud_container, "gcloud", "config", "set", "account", "someone@example.com")
    assert status.probe("foo-dev") == ("", False, "")


def test_the_probe_reads_the_credentials_file_and_the_current_context_of_the_target_only(
    gcloud_container,
):
    run(*gcloud_container, "sh", "-c", 'echo "{}" > "$GOOGLE_APPLICATION_CREDENTIALS"')
    for target in ("dev", "prod"):
        config = [
            *gcloud_container,
            "kubectl",
            "--kubeconfig",
            f"/root/.kube/targets/foo-{target}",
            "config",
        ]
        run(*config, "set-context", f"{target}-context")
        run(*config, "use-context", f"{target}-context")
    assert status.probe("foo-dev") == ("", True, "dev-context")
    assert status.probe("") == ("", True, "")
