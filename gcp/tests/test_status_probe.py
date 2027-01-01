import subprocess
from pathlib import Path

import pytest

from gcp_cli.commands import status

from .fake import Reply

AUTH = ("gcloud", "auth", "list", "--filter=status:ACTIVE", "--format=value(account)")
PRINTENV = ("printenv", "HOME", "GOOGLE_APPLICATION_CREDENTIALS")


def kubeconfig(home, target):
    return f"--kubeconfig={home}/.kube/targets/{target}"


@pytest.fixture(autouse=True)
def prepare(fake_cloud, tmp_path, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    monkeypatch.setenv("KUBECONFIG", "/tmp/kubeconfig")
    fake_cloud.reply(*AUTH)
    fake_cloud.reply(*PRINTENV, stdout=f"{tmp_path}\n{tmp_path / 'adc.json'}\n")

    def test(args, options):
        path = Path(args[2])
        return Reply(code=0 if path.is_file() and path.stat().st_size else 1)

    def context(args, options):
        path = Path(args[3].removeprefix("--kubeconfig="))
        return Reply(path.read_text()) if path.is_file() else Reply(code=1)

    fake_cloud.on("test", "-s", handler=test)
    fake_cloud.on("kubectl", "config", "current-context", handler=context)


def test_with_nobody_signed_in_the_probe_finds_no_account_no_credentials_and_no_context(
    fake_cloud, tmp_path
):
    assert status.probe("foo-dev") == ("", False, "")
    assert fake_cloud.calls == [
        AUTH,
        PRINTENV,
        ("test", "-s", str(tmp_path / "adc.json")),
        ("kubectl", "config", "current-context", kubeconfig(tmp_path, "foo-dev")),
    ]
    for options in fake_cloud.options:
        assert "GCP_TARGET" not in options["env"]
        assert "KUBECONFIG" not in options["env"]


def test_the_probe_reads_the_credentials_file_and_the_current_context_of_the_target_only(
    fake_cloud, tmp_path
):
    (tmp_path / "adc.json").write_text("{}")
    targets = tmp_path / ".kube/targets"
    targets.mkdir(parents=True)
    for target in ("dev", "prod"):
        (targets / f"foo-{target}").write_text(f"{target}-context\n")
    assert status.probe("foo-dev") == ("", True, "dev-context")
    fake_cloud.calls.clear()
    assert status.probe("") == ("", True, "")
    assert not fake_cloud.commands("kubectl")


def test_a_probe_failure_other_than_a_missing_file_or_context_raises(fake_cloud):
    fake_cloud.reply("test", "-s", code=2)
    with pytest.raises(subprocess.CalledProcessError):
        status.probe("foo-dev")
