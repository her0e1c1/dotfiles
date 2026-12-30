import subprocess
from itertools import takewhile
from typing import Annotated

import typer
from typer._click import Context
from typer.core import TyperCommand

from gcp_cli.options import Command
from gcp_cli.runner import execute

app = typer.Typer(help="Manage Cloud SQL clients, backups and local services.")


@app.command()
def proxy() -> None:
    """Restart the Cloud SQL proxy for the selected target."""
    execute("./lib/sql.sh", "up", "-d", "--force-recreate", "proxy-sql")


@app.command()
def mysql_client(
    mysql8: Annotated[
        int,
        typer.Option(
            "-8", count=True, show_default=False, help="Use the MySQL 8.0 client."
        ),
    ] = 0,
) -> None:
    """Wait for the proxy and open MySQL."""
    if mysql8 > 1:
        raise typer.BadParameter("Pass -8 only once.")
    execute("./lib/sql.sh", "run", "--rm", "-q", "mysql8" if mysql8 else "mysql")


@app.command()
def adminer() -> None:
    """Restart Adminer and print its URL on the host."""
    subprocess.run(
        ["./lib/sql.sh", "up", "-d", "--wait", "--force-recreate", "adminer"],
        check=True,
    )
    address = subprocess.check_output(
        ["./lib/sql.sh", "port", "adminer", "8080"], text=True
    )
    print(f"Adminer: http://{address.rstrip()}/")


@app.command()
def schemaspy() -> None:
    """Generate a SchemaSpy report in .docker/schemaspy/<target>."""
    execute("./lib/sql.sh", "run", "--rm", "schemaspy")


class Backup(Command):
    option_prefix = "--"


@app.command(cls=Backup)
def backup(
    description: Annotated[str | None, typer.Option()] = None,
    location: Annotated[
        str | None, typer.Option(help="Where to store the backup.")
    ] = None,
) -> None:
    """Back up the selected instance and wait for completion."""
    if description == "" or location == "":
        raise typer.BadParameter("Provide a non-empty description or location.")
    args = []
    if description is not None:
        args.append(f"--description={description}")
    if location is not None:
        args.append(f"--location={location}")
    execute("./run.sh", "bash", "container/mysql.sh", "backup", *args)


class UpgradeCheck(TyperCommand):
    def parse_args(self, ctx: Context, args: list[str]) -> list[str]:
        before = takewhile(lambda arg: arg != "--", args)
        if any(arg in ("-h", "--help") for arg in before):
            args = ["--help"]
        elif args[:1] != ["--"]:
            args = ["--", *args]
        return super().parse_args(ctx, args)


@app.command(
    cls=UpgradeCheck,
    help="Pass options to MySQL Shell and save the report in upgrade-check.<target>.txt.",
)
def upgrade_check(
    args: Annotated[
        list[str] | None,
        typer.Argument(help="Use -- before MySQL Shell flags to forward --help."),
    ] = None,
) -> None:
    execute(
        "./lib/sql.sh",
        "run",
        "--rm",
        "-q",
        "mysql",
        "bash",
        "container/mysql.sh",
        "upgrade-check",
        *(args or []),
    )


@app.command()
def down() -> None:
    """Stop the selected target's SQL services and keep shared credentials."""
    execute("./lib/sql.sh", "down")
