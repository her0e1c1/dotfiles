import os
from pathlib import Path

import pytest

from ..support import run, stub


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", f"{tmp_path}/gcloud-config")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    monkeypatch.setenv("INSTANCE_NAME", "source")
    Path(os.environ["CALLS"]).touch()
    stub(
        tmp_path / "gcloud",
        r"""#!/usr/bin/env bash
set -eu
IFS='|'
echo "$*" >>"$CALLS"
case "$2 $3" in
  "backups create") echo "${OPERATION_ID-op-1}"; exit "${CREATE_EXIT:-0}" ;;
  "operations wait") exit "${WAIT_EXIT:-0}" ;;
  "operations describe") echo RUNNING ;;
  *) exit 1 ;;
esac
""",
    )


def test_backup_starts_in_the_background_and_waits_for_its_operation():
    result = run(
        "src/container/mysql.py",
        "backup",
        "--description=pre release",
        "--location=asia",
        separate=True,
    )
    assert "sample-project/source" in result.stderr
    assert (
        Path(os.environ["CALLS"]).read_text()
        == r"""sql|backups|create|--project=sample-project|--instance=source|--async|--format=value(name)|--description=pre release|--location=asia
sql|operations|wait|op-1|--project=sample-project|--timeout=3600
"""
    )


def test_backup_stops_when_the_create_request_fails():
    run("src/container/mysql.py", "backup", code=None, CREATE_EXIT="1")
    assert len(Path(os.environ["CALLS"]).read_text().splitlines()) == 1


def test_backup_stops_when_the_create_request_returns_no_operation_id():
    result = run("src/container/mysql.py", "backup", code=None, OPERATION_ID="")
    assert "No operation ID" in result.stdout
    assert len(Path(os.environ["CALLS"]).read_text().splitlines()) == 1


def test_backup_reports_the_operation_status_when_the_wait_fails():
    result = run("src/container/mysql.py", "backup", code=None, WAIT_EXIT="1")
    assert (
        "sql|operations|describe|op-1|--project=sample-project|--format=value(status)"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert "RUNNING" in result.stdout


def test_backup_rejects_a_missing_project_and_options_that_change_the_project_or_format():
    run("src/container/mysql.py", "backup", code=None, CLOUDSDK_CORE_PROJECT="")
    run("src/container/mysql.py", "backup", "--project=another", code=None)
    run("src/container/mysql.py", "backup", "--format=json", code=None)
    assert not (
        Path(os.environ["CALLS"]).exists() and Path(os.environ["CALLS"]).stat().st_size
    )
