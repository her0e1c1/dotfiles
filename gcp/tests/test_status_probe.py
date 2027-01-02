import subprocess
import threading

import pytest

from gcp_cli.commands import status

from .fake import Container

TOKEN = "ya29.secret-token"


@pytest.fixture
def container(fake_cloud, tmp_path, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    monkeypatch.setenv("KUBECONFIG", "/tmp/kubeconfig")
    emulated = Container(tmp_path)
    fake_cloud.on(handler=emulated)
    return emulated


def test_with_nobody_signed_in_the_probe_finds_no_account_no_credentials_and_no_context(
    container, fake_cloud
):
    result = status.probe("foo-dev")
    assert result == status.Probe(
        "", "ERROR: (gcloud.auth.print-access-token) cannot refresh the token", "", ""
    )
    for options in fake_cloud.options:
        assert "GCP_TARGET" not in options["env"]
        assert "KUBECONFIG" not in options["env"]


def test_working_credentials_pass_without_any_token_leaving_the_container(container):
    container.account = "user@example.com"
    container.token = TOKEN
    container.adc_token = TOKEN
    container.adc.write_text("{}")
    container.kubeconfig("foo-dev", "dev-context")
    assert status.probe("foo-dev") == status.Probe(
        "user@example.com", None, None, "dev-context"
    )
    assert any("print-access-token" in call for call in container.gcloud_calls())
    assert not any(TOKEN in reply.stdout + reply.stderr for reply in container.replies)


def test_tokens_that_cannot_be_refreshed_keep_gclouds_error(container):
    container.account = "user@example.com"
    container.adc.write_text("{}")
    assert status.probe("foo-dev") == status.Probe(
        "user@example.com",
        "ERROR: (gcloud.auth.print-access-token) cannot refresh the token",
        "ERROR: (gcloud.auth.application-default.print-access-token) cannot refresh the token",
        "",
    )


def test_without_a_credentials_file_the_probe_skips_gclouds_slow_adc_lookup(container):
    container.adc_token = TOKEN
    assert status.probe("foo-dev").adc_error == ""
    assert not any("application-default" in call for call in container.gcloud_calls())
    container.adc.write_text("")
    assert status.probe("foo-dev").adc_error == ""
    container.adc.write_text("{}")
    assert status.probe("foo-dev").adc_error is None


def test_the_probe_reads_the_current_context_of_the_target_only(container, fake_cloud):
    container.kubeconfig("foo-dev", "dev-context")
    container.kubeconfig("foo-prod", "prod-context")
    assert status.probe("foo-prod").context == "prod-context"
    fake_cloud.calls.clear()
    assert status.probe("").context == ""
    assert not any("kubectl" in " ".join(call) for call in fake_cloud.calls)


def test_the_probe_runs_its_container_checks_at_once(container, fake_cloud):
    barrier = threading.Barrier(4, timeout=10)

    def together(args, options):
        barrier.wait()
        return container(args, options)

    fake_cloud.on(handler=together)
    assert status.probe("foo-dev").context == ""


def test_a_probe_failure_other_than_a_missing_credential_or_context_raises(
    container, fake_cloud
):
    fake_cloud.reply("sh", "-c", code=2)
    with pytest.raises(subprocess.CalledProcessError):
        status.probe("foo-dev")
    fake_cloud.reply("sh", "-c", code=1)
    fake_cloud.reply("gcloud", code=1)
    with pytest.raises(subprocess.CalledProcessError):
        status.probe("foo-dev")
