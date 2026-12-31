from pathlib import Path

import pytest

from ..support import run, stub

REPORT = Path("upgrade-check.dev.txt")


@pytest.fixture(autouse=True)
def prepare(cli, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("MYSQL_USER", "wrong-user")
    monkeypatch.setenv("MYSQL_PWD", "wrong-password")
    monkeypatch.setenv("MYSQL_DATABASE", "wrong-db")
    target = Path.home() / ".config/gcp/dev.env"
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text("LOCATION=asia-northeast1-a\n")
    Path("bin").mkdir(exist_ok=True)
    stub(
        Path("bin/docker"),
        r"""#!/usr/bin/env python3
import json
import os
import sys
from pathlib import Path

args = sys.argv[1:]
assert args[:7] == [
    "compose", "-p", "dev-gcp-dev", "--env-file", str(Path.home() / ".config/gcp/dev.env"),
    "-f", "compose.sql.yaml",
]
assert os.environ["GCP_SQL_REGION"] == "asia-northeast1"
assert not {"MYSQL_PWD", "MYSQL_USER", "MYSQL_DATABASE"} & os.environ.keys()
args = args[7:]
if args[0] == "config":
    assert args == ["config", "--format", "json"]
    settings = {
        "MYSQL_USER": os.getenv("USER_VALUE", "test user"),
        "MYSQL_PWD": os.getenv("PASSWORD_VALUE", "test $$password *"),
        "MYSQL_HOST": "proxy-sql",
        "MYSQL_PORT": "3306",
    }
    print(json.dumps({"services": {
        "mysql": {"command": ["mysql", "--get-server-public-key"],
                  "environment": {**settings, "MYSQL_DATABASE": "test db"}},
        "mysql8": {"command": ["mysql"], "environment": settings},
    }}))
    sys.exit(int(os.getenv("CONFIG_EXIT", "0")))
Path("args").write_text("\n".join(args))
if args[3] == "-T":
    assert sys.stdin.read() == "test $password *\n"
    print("upgrade check\nsecond line")
else:
    sys.stdout.write(sys.stdin.read())
sys.exit(int(os.getenv("CLIENT_EXIT", "0")))
""",
    )


def test_mysql_client_passes_the_login_and_database_and_returns_the_client_status():
    result = run(
        "gcp",
        "sql",
        "mysql-client",
        stdin="SELECT 1\n",
        CLIENT_EXIT="7",
        code=7,
        separate=True,
    )
    assert result.stdout == "SELECT 1"
    assert not result.stderr
    assert Path("args").read_text().splitlines() == [
        "run",
        "--rm",
        "-q",
        "mysql",
        "mysql",
        "--get-server-public-key",
        "--protocol=TCP",
        "-h",
        "proxy-sql",
        "-P",
        "3306",
        "-u",
        "test user",
        "test db",
    ]


def test_mysql_client_8_uses_no_public_key_flag_or_database():
    run("gcp", "sql", "mysql-client", "-8")
    assert Path("args").read_text().splitlines() == [
        "run",
        "--rm",
        "-q",
        "mysql8",
        "mysql",
        "--protocol=TCP",
        "-h",
        "proxy-sql",
        "-P",
        "3306",
        "-u",
        "test user",
    ]


def test_upgrade_check_passes_password_on_stdin_and_preserves_literal_arguments():
    options = [
        "--target-version=8.4.0",
        "two words",
        "",
        "$(touch injected)",
        "*",
        "--help",
    ]
    result = run("gcp", "sql", "upgrade-check", "--", *options, separate=True)
    assert result.stdout == "upgrade check\nsecond line"
    assert not result.stderr
    assert not Path("injected").exists()
    assert Path("args").read_text().splitlines() == [
        "run",
        "--rm",
        "-q",
        "-T",
        "mysql",
        "mysqlsh",
        "--mysql",
        "--host=proxy-sql",
        "--port=3306",
        "--user=test user",
        "--passwords-from-stdin",
        "--",
        "util",
        "check-for-server-upgrade",
        *options,
    ]
    assert REPORT.read_text() == result.stdout + "\n"


def test_upgrade_check_requires_separator_before_flags_and_forwards_the_rest():
    result = run(
        "gcp", "sql", "upgrade-check", "--target-version=8.4.0", code=2, separate=True
    )
    assert not result.stdout
    result = run("gcp", "sql", "upgrade-check", "--help", separate=True)
    assert result.stdout.startswith("Usage: gcp sql upgrade-check")
    for options in (["-hfoo", "--", "--help", "two words"], ["--", "--help"]):
        run("gcp", "sql", "upgrade-check", "--", *options)
        assert Path("args").read_text().splitlines()[-len(options) :] == options


def test_failed_upgrade_check_keeps_the_previous_report_and_cleans_up():
    REPORT.write_text("previous\n")
    result = run("gcp", "sql", "upgrade-check", code=5, CLIENT_EXIT="5")
    assert result.stdout == "upgrade check\nsecond line"
    assert REPORT.read_text() == "previous\n"
    assert not list(Path.cwd().glob(f"{REPORT.name}.*"))


@pytest.mark.parametrize("command", ["mysql-client", "upgrade-check"])
def test_missing_login_stops_before_starting_the_proxy_or_creating_a_report(command):
    result = run("gcp", "sql", command, code=1, USER_VALUE="")
    assert "MYSQL_USER is required" in result.stdout
    result = run("gcp", "sql", command, code=1, PASSWORD_VALUE="")
    assert "MYSQL_PWD is required" in result.stdout
    assert not Path("args").exists()
    assert not REPORT.exists()


def test_compose_config_failure_keeps_credentials_private_and_stops_before_client():
    result = run("gcp", "sql", "upgrade-check", code=9, CONFIG_EXIT="9", separate=True)
    assert not result.stdout
    assert not result.stderr
    assert not Path("args").exists()
    assert not REPORT.exists()
