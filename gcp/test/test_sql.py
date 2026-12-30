import os
import subprocess
from unittest.mock import Mock

import pytest

from gcp_cli.runner import PYTHON, ROOT
from gcp_cli.workers import backup

SQL = ROOT / "sql.sh"
SCRIPTS = ROOT / "scripts/mysql"


@pytest.mark.parametrize(
    "args,expected",
    [
        (("sql-proxy",), ("up", "-d", "--force-recreate", "proxy-sql")),
        (("sql-mysql-client",), ("run", "--rm", "-q", "mysql")),
        (("sql-mysql-client", "-8"), ("run", "--rm", "-q", "mysql8")),
        (("sql-schemaspy",), ("run", "--rm", "schemaspy")),
        (("sql-down",), ("down",)),
    ],
)
def test_sql_commands(cli, commands, args, expected):
    cli(*args)
    commands.assert_called_once()
    assert commands.call_args.args[0] == (SQL, *expected)


def test_adminer_waits_for_service_and_reports_published_port(cli, commands):
    commands.return_value.stdout = "127.0.0.1:49153\n"
    assert cli("sql-adminer").stdout == "Adminer: http://127.0.0.1:49153/\n"
    assert [call.args[0] for call in commands.call_args_list] == [
        (SQL, "up", "-d", "--wait", "--force-recreate", "adminer"),
        (SQL, "port", "adminer", "8080"),
    ]


def test_upgrade_forwards_options_and_literal_arguments(cli, commands):
    options = ("--target-version=8.4.0", "two words", "$(touch injected)")
    cli("sql-upgrade-check", *options)
    assert commands.call_args.args[0] == (
        SQL,
        "run",
        "--rm",
        "-q",
        "mysql",
        "bash",
        "scripts/mysql/check-for-server-upgrade.sh",
        *options,
    )


@pytest.mark.parametrize(
    "args,expected",
    [
        ((), ()),
        (
            ("--description", "pre release", "--location", "asia"),
            ("--description=pre release", "--location=asia"),
        ),
    ],
)
def test_backup_passes_only_known_options(cli, commands, args, expected):
    cli("sql-backup", *args)
    assert commands.call_args.args[0] == (
        ROOT / "run.sh",
        PYTHON,
        "-B",
        "-m",
        "src.gcp_cli.workers.backup",
        *expected,
    )


@pytest.mark.parametrize(
    "flag", ["--description=", "--location=", "--project=another", "--format=json"]
)
def test_backup_invalid_option_rejected_on_host(cli, commands, flag):
    cli("sql-backup", flag, code=2)
    commands.assert_not_called()


@pytest.fixture
def wait(monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    monkeypatch.setenv("INSTANCE_NAME", "source")
    wait = Mock(return_value=0)
    monkeypatch.setattr(subprocess, "call", wait)
    return wait


def test_backup_creates_asynchronously_then_waits(commands, wait, capsys):
    commands.return_value.stdout = "op-1\n"
    backup.backup(["--description=pre release", "--location=asia"])
    assert "sample-project/source" in capsys.readouterr().err
    commands.assert_called_once()
    assert commands.call_args.args[0] == [
        "gcloud",
        "sql",
        "backups",
        "create",
        "--project=sample-project",
        "--instance=source",
        "--async",
        "--format=value(name)",
        "--description=pre release",
        "--location=asia",
    ]
    wait.assert_called_once_with(
        [
            "gcloud",
            "sql",
            "operations",
            "wait",
            "op-1",
            "--project=sample-project",
            "--timeout=3600",
        ]
    )


@pytest.mark.parametrize("key", ["CLOUDSDK_CORE_PROJECT", "INSTANCE_NAME"])
def test_missing_backup_settings_skip_creation(monkeypatch, commands, wait, key):
    monkeypatch.delenv(key)
    with pytest.raises(SystemExit, match=key):
        backup.backup([])
    commands.assert_not_called()
    wait.assert_not_called()


@pytest.mark.parametrize("status", [0, 7])
def test_creation_failure_or_missing_operation_skips_wait(commands, wait, status):
    commands.return_value.returncode = status
    with pytest.raises(SystemExit) as error:
        backup.backup([])
    if status:
        assert error.value.code == status
    else:
        assert "No operation ID" in str(error.value)
    commands.assert_called_once()
    wait.assert_not_called()


@pytest.mark.parametrize("code,last", [(0, "RUNNING"), (3, "unknown")])
def test_failed_backup_wait_reports_last_status(commands, wait, code, last):
    commands.side_effect = [
        subprocess.CompletedProcess([], 0, "op-1"),
        subprocess.CompletedProcess([], code, "RUNNING"),
    ]
    wait.return_value = 1
    with pytest.raises(SystemExit, match=f"Last status: {last}"):
        backup.backup([])
    assert commands.call_args.args[0] == [
        "gcloud",
        "sql",
        "operations",
        "describe",
        "op-1",
        "--project=sample-project",
        "--format=value(status)",
    ]


@pytest.fixture
def mysql(tmp_path):
    report = tmp_path / "upgrade check.txt"
    shell = tmp_path / "mysqlsh"
    shell.write_text(
        '#!/bin/sh\nIFS= read -r password\n[ "$password" = "$MYSQL_PWD" ] || exit 9\n'
        'printf "%s\\n" "$@"\nexit "${MYSQLSH_EXIT:-0}"\n'
    )
    client = tmp_path / "mysql"
    client.write_text('#!/bin/sh\nprintf "%s\\n" "$@"\n')
    for stub in (shell, client):
        stub.chmod(0o700)

    def run(script, *options, **settings):
        return subprocess.run(
            ["bash", SCRIPTS / script, *options],
            capture_output=True,
            text=True,
            check=False,
            env={
                "PATH": f"{tmp_path}:{os.environ['PATH']}",
                "MYSQL_USER": "test",
                "MYSQL_PWD": "test password",
                "MYSQL_HOST": "proxy-sql",
                "MYSQL_PORT": "3306",
                "OUTPUT_FILE": str(report),
                **settings,
            },
        )

    return run, report


def test_failed_upgrade_keeps_previous_report(mysql):
    run, report = mysql
    report.write_text("previous")
    result = run("check-for-server-upgrade.sh", MYSQLSH_EXIT="7")
    assert result.returncode == 7
    assert report.read_text() == "previous"


def test_upgrade_prints_saved_report_and_passes_password_only_on_stdin(mysql):
    run, report = mysql
    result = run("check-for-server-upgrade.sh", "--target-version=8.4.0")
    assert result.returncode == 0
    assert result.stdout == report.read_text()
    assert "test password" not in result.stdout + result.stderr
    assert "--passwords-from-stdin" in result.stdout
    assert result.stdout.splitlines()[-2:] == ["check-for-server-upgrade", "--target-version=8.4.0"]


@pytest.mark.parametrize("script", ["client.sh", "check-for-server-upgrade.sh"])
@pytest.mark.parametrize("key", ["MYSQL_USER", "MYSQL_PWD"])
def test_missing_mysql_login_stops_before_command_or_report(mysql, script, key):
    run, report = mysql
    result = run(script, **{key: ""})
    assert result.returncode != 0
    assert f"{key} is required" in result.stderr
    assert not result.stdout and not report.exists()


def test_client_does_not_need_database(mysql):
    run, _ = mysql
    result = run("client.sh")
    assert result.returncode == 0
    assert result.stdout.splitlines() == [
        "--protocol=TCP",
        "-h",
        "proxy-sql",
        "-P",
        "3306",
        "-u",
        "test",
    ]
