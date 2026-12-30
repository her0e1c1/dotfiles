import os
import sys
from pathlib import Path

import pytest

from ..support import run, stub, workflow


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
    stub(
        tmp_path / "mysqlsh",
        r"""#!/usr/bin/env bash
set -eu
IFS= read -r password
[[ "$password" == "$MYSQL_PWD" ]]
echo "upgrade check: $*"
exit "${MYSQLSH_EXIT:-0}"
""",
    )
    monkeypatch.setenv("MYSQL_USER", "test")
    monkeypatch.setenv("MYSQL_PWD", "test password")
    monkeypatch.setenv("MYSQL_HOST", "proxy-sql")
    monkeypatch.setenv("MYSQL_PORT", "3306")
    monkeypatch.setenv("OUTPUT_FILE", f"{tmp_path}/upgrade check.txt")
    Path(os.environ["OUTPUT_FILE"]).write_text("previous\n")


def test_backup_starts_in_the_background_and_waits_for_its_operation():
    result = run(
        *workflow("sql.backup"),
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
    run(*workflow("sql.backup"), code=None, CREATE_EXIT="1")
    assert len(Path(os.environ["CALLS"]).read_text().splitlines()) == 1


def test_backup_stops_when_the_create_request_returns_no_operation_id():
    result = run(*workflow("sql.backup"), code=None, OPERATION_ID="")
    assert "No operation ID" in result.stdout
    assert len(Path(os.environ["CALLS"]).read_text().splitlines()) == 1


def test_backup_reports_the_operation_status_when_the_wait_fails():
    result = run(*workflow("sql.backup"), code=None, WAIT_EXIT="1")
    assert (
        "sql|operations|describe|op-1|--project=sample-project|--format=value(status)"
        in Path(os.environ["CALLS"]).read_text().splitlines()
    )
    assert "RUNNING" in result.stdout


def test_backup_rejects_a_missing_project_and_options_that_change_the_project_or_format():
    run(*workflow("sql.backup"), code=None, CLOUDSDK_CORE_PROJECT="")
    run(*workflow("sql.backup"), "--project=another", code=None)
    run(*workflow("sql.backup"), "--format=json", code=None)
    assert not (
        Path(os.environ["CALLS"]).exists() and Path(os.environ["CALLS"]).stat().st_size
    )


def upgrade_check(*args):
    return [
        sys.executable,
        "-c",
        "import os, sys; from pathlib import Path; from gcp_cli.sql import save_report; "
        "save_report(['bash', 'container/mysql.sh', 'upgrade-check', *sys.argv[1:]], os.environ.copy(), Path(os.environ['OUTPUT_FILE']))",
        *args,
    ]


def test_a_failed_upgrade_check_keeps_the_previous_report():
    run(*upgrade_check(), code=None, MYSQLSH_EXIT="1")
    assert "previous" in Path(os.environ["OUTPUT_FILE"]).read_text().splitlines()


def test_the_upgrade_check_prints_its_report_and_saves_the_same_text(tmp_path):
    (tmp_path / "out").write_text(
        run(
            *upgrade_check("--target-version=8.4.0"),
            separate=True,
        ).stdout
        + "\n"
    )
    assert (
        "check-for-server-upgrade --target-version=8.4.0"
        in Path(os.environ["OUTPUT_FILE"]).read_text()
    )
    assert (tmp_path / "out").read_bytes() == Path(
        os.environ["OUTPUT_FILE"]
    ).read_bytes()


def test_the_upgrade_check_names_a_missing_login_before_it_creates_anything(tmp_path):
    for key in ["MYSQL_USER", "MYSQL_PWD"]:
        result = run(
            "env",
            f"{key}=",
            "OUTPUT_FILE=" + f"{tmp_path}/missing/report",
            "bash",
            "container/mysql.sh",
            "upgrade-check",
            code=None,
        )
        assert f"{key} is required" in result.stdout


def test_the_client_names_a_missing_login_and_needs_no_database(tmp_path):
    stub(tmp_path / "mysql", '#!/bin/sh\necho "$*" >>"$CALLS"\n')
    for key in ["MYSQL_USER", "MYSQL_PWD"]:
        result = run(
            "env", f"{key}=", "bash", "container/mysql.sh", "client", code=None
        )
        assert f"{key} is required" in result.stdout
    run("env", "-u", "MYSQL_DATABASE", "bash", "container/mysql.sh", "client")
    assert (
        Path(os.environ["CALLS"]).read_text()
        == "--protocol=TCP -h proxy-sql -P 3306 -u test\n"
    )
