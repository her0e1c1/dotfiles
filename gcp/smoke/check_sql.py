import os
from pathlib import Path

from tests.support import run, stub

from .base import SmokeCase

REPORT = Path("upgrade-check.dev.txt")


class SQL(SmokeCase):
    def setUp(self):
        super().setUp()
        os.environ["GCP_TARGET"] = "dev"
        os.environ["MYSQL_USER"] = "wrong-user"
        os.environ["MYSQL_PWD"] = "wrong-password"
        os.environ["MYSQL_DATABASE"] = "wrong-db"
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
if args[:3] == ["compose", "-p", "gcp"] and args[7] == "config":
    os.execv(os.environ["REAL_DOCKER"], sys.argv)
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

    def test_mysql_client_passes_the_login_and_database_and_returns_the_client_status(
        self,
    ):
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

    def test_mysql_client_8_uses_no_public_key_flag_or_database(self):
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

    def test_upgrade_check_passes_password_on_stdin_and_preserves_literal_arguments(
        self,
    ):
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

    def test_upgrade_check_requires_separator_before_flags_and_forwards_the_rest(self):
        result = run(
            "gcp",
            "sql",
            "upgrade-check",
            "--target-version=8.4.0",
            code=2,
            separate=True,
        )
        assert not result.stdout
        result = run("gcp", "sql", "upgrade-check", "--help", separate=True)
        assert result.stdout.startswith("Usage: gcp sql upgrade-check")
        for options in (["-hfoo", "--", "--help", "two words"], ["--", "--help"]):
            run("gcp", "sql", "upgrade-check", "--", *options)
            assert Path("args").read_text().splitlines()[-len(options) :] == options

    def test_failed_upgrade_check_keeps_the_previous_report_and_cleans_up(self):
        REPORT.write_text("previous\n")
        result = run("gcp", "sql", "upgrade-check", code=5, CLIENT_EXIT="5")
        assert result.stdout == "upgrade check\nsecond line"
        assert REPORT.read_text() == "previous\n"
        assert not list(Path.cwd().glob(f"{REPORT.name}.*"))

    def test_missing_login_stops_before_starting_the_proxy_or_creating_a_report(self):
        for command in ("mysql-client", "upgrade-check"):
            with self.subTest(command=command):
                result = run("gcp", "sql", command, code=1, USER_VALUE="")
                assert "MYSQL_USER is required" in result.stdout
                result = run("gcp", "sql", command, code=1, PASSWORD_VALUE="")
                assert "MYSQL_PWD is required" in result.stdout
                assert not Path("args").exists()
                assert not REPORT.exists()

    def test_compose_config_failure_keeps_credentials_private_and_stops_before_client(
        self,
    ):
        result = run(
            "gcp", "sql", "upgrade-check", code=9, CONFIG_EXIT="9", separate=True
        )
        assert not result.stdout
        assert not result.stderr
        assert not Path("args").exists()
        assert not REPORT.exists()

    def test_sql_adminer_starts_and_queries_the_port_with_the_same_target_and_region(
        self,
    ):
        Path("bin/docker").unlink()
        stub(
            Path("bin/docker"),
            r"""#!/bin/sh
if [ "$3" = gcp ] && [ "$8" = config ]; then exec "$REAL_DOCKER" "$@"; fi
printf '%s\n' "$GCP_SQL_REGION $*" >>calls
case $8 in
up) echo LOCATION=us-central1 >"$HOME/.config/gcp/dev.env" ;;
port) echo 127.0.0.1:12345 ;;
esac
""",
        )
        result = run("gcp", "sql", "adminer", separate=True)
        assert result.stdout == "Adminer: http://127.0.0.1:12345/"
        prefix = f"asia-northeast1 compose -p dev-gcp-dev --env-file {Path.home()}/.config/gcp/dev.env -f compose.sql.yaml"
        assert (
            Path("calls").read_text()
            == f"{prefix} up -d --wait --force-recreate adminer\n{prefix} port adminer 8080"
            + "\n"
        )
