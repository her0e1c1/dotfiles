import pytest

from gcp_cli.commands.sql import create_backup
from gcp_cli.runner import handle_errors

CREATE = ("gcloud", "sql", "backups", "create")
WAIT = ("gcloud", "sql", "operations", "wait")
DESCRIBE = ("gcloud", "sql", "operations", "describe")


def run_backup(*args):
    try:
        with handle_errors():
            create_backup(*args)
    except SystemExit as error:
        return error.code
    return 0


def gcloud_calls(fake_cloud):
    return [call for call in fake_cloud.calls if call[0] == "gcloud"]


@pytest.fixture(autouse=True)
def prepare(fake_cloud):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="sample-project", INSTANCE_NAME="source")
    fake_cloud.reply(*CREATE, stdout="op-1\n")
    fake_cloud.reply(*WAIT)
    fake_cloud.reply(*DESCRIBE, stdout="RUNNING\n")


def test_backup_starts_in_the_background_and_waits_for_its_operation(
    fake_cloud, capsys
):
    assert run_backup("pre release", "asia") == 0
    assert "sample-project/source" in capsys.readouterr().err
    assert gcloud_calls(fake_cloud) == [
        (
            *CREATE,
            "--project=sample-project",
            "--instance=source",
            "--async",
            "--format=value(name)",
            "--description=pre release",
            "--location=asia",
        ),
        (*WAIT, "op-1", "--project=sample-project", "--timeout=3600"),
    ]


def test_backup_stops_when_the_create_request_fails(fake_cloud):
    fake_cloud.reply(*CREATE, stdout="op-1\n", code=1)
    assert run_backup() == 1
    assert len(gcloud_calls(fake_cloud)) == 1


def test_backup_stops_when_the_create_request_returns_no_operation_id(
    fake_cloud, capsys
):
    fake_cloud.reply(*CREATE)
    assert run_backup() == 1
    assert "No operation ID" in capsys.readouterr().err
    assert len(gcloud_calls(fake_cloud)) == 1


def test_backup_reports_the_operation_status_when_the_wait_fails(fake_cloud, capsys):
    fake_cloud.reply(*WAIT, code=1)
    assert run_backup() == 1
    assert gcloud_calls(fake_cloud)[-1] == (
        *DESCRIBE,
        "op-1",
        "--project=sample-project",
        "--format=value(status)",
    )
    assert "RUNNING" in capsys.readouterr().err


def test_backup_rejects_a_missing_project(fake_cloud):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="", INSTANCE_NAME="source")
    assert run_backup() == 2
    assert not gcloud_calls(fake_cloud)
