from typing import Annotated

import typer

from .runner import ROOT, fail, invoke, worker


def compose(*args, capture=False):
    return invoke(ROOT / "sql.sh", *args, capture=capture)


def sql_proxy():
    """Restart the Cloud SQL proxy."""
    compose("up", "-d", "--force-recreate", "proxy-sql")


def sql_mysql_client(
    mysql8: Annotated[
        bool, typer.Option("-8", help="Use MySQL 8.0 without --get-server-public-key.")
    ] = False,
):
    """Wait for the Cloud SQL proxy and open the MySQL client."""
    compose("run", "--rm", "-q", "mysql8" if mysql8 else "mysql")


def sql_adminer():
    """Restart Adminer and print its URL."""
    compose("up", "-d", "--wait", "--force-recreate", "adminer")
    address = compose("port", "adminer", "8080", capture=True).stdout.strip()
    typer.echo(f"Adminer: http://{address}/")


def sql_schemaspy():
    """Generate the SchemaSpy report in .docker/schemaspy/$GCP_TARGET."""
    compose("run", "--rm", "schemaspy")


def sql_backup(description: str | None = None, location: str | None = None):
    """Back up the Cloud SQL instance and wait for the backup to finish."""
    args = []
    for key, value in (("description", description), ("location", location)):
        if value == "":
            fail(f"--{key} requires a value.")
        if value is not None:
            args.append(f"--{key}={value}")
    worker("backup", *args)


def sql_upgrade_check(
    args: Annotated[
        list[str] | None, typer.Argument(help="Options such as --target-version=8.4.0.")
    ] = None,
):
    """Check for a MySQL upgrade and save upgrade-check.$GCP_TARGET.txt."""
    compose(
        "run",
        "--rm",
        "-q",
        "mysql",
        "bash",
        "scripts/mysql/check-for-server-upgrade.sh",
        *(args or []),
    )


def sql_down():
    """Stop SQL services for this target and keep shared credentials."""
    compose("down")
