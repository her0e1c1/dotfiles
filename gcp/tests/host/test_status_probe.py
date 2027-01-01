import pytest

from gcp_cli.commands import status

from ..support import stub


@pytest.fixture(autouse=True)
def prepare(mock_cloud, tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("GOOGLE_APPLICATION_CREDENTIALS", str(tmp_path / "adc.json"))
    stub(
        tmp_path / "cloud",
        r"""#!/bin/sh
set -eu
case "$*" in
  "gcloud auth list --filter=status:ACTIVE --format=value(account)") exit 0 ;;
  "printenv HOME GOOGLE_APPLICATION_CREDENTIALS") printf '%s\n' "$HOME" "$GOOGLE_APPLICATION_CREDENTIALS" ;;
  "test -s "*) exec "$@" ;;
  "kubectl config current-context --kubeconfig="*)
    file=${4#--kubeconfig=}
    test -f "$file" && cat "$file" ;;
  *) exit 99 ;;
esac
""",
    )


def test_with_nobody_signed_in_the_probe_finds_no_account_no_credentials_and_no_context():
    assert status.probe("foo-dev") == ("", False, "")


def test_the_probe_reads_the_credentials_file_and_the_current_context_of_the_target_only(
    tmp_path,
):
    (tmp_path / "adc.json").write_text("{}")
    targets = tmp_path / ".kube/targets"
    targets.mkdir(parents=True)
    for target in ("dev", "prod"):
        (targets / f"foo-{target}").write_text(f"{target}-context\n")
    assert status.probe("foo-dev") == ("", True, "dev-context")
    assert status.probe("") == ("", True, "")
