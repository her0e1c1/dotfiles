import os
import subprocess
from pathlib import Path
from typing import Annotated, Never

import typer

from gcp_cli.options import single_value
from gcp_cli.runner import execute, fail
from gcp_cli.sql import backup as create_backup
from gcp_cli.sql import save_report
from gcp_cli.target import read_target, target_file

app = typer.Typer(help="Manage Cloud SQL clients, backups and local services.")


def compose() -> tuple[list[str], dict[str, str]]:
    name = os.getenv("GCP_TARGET", "")
    path = target_file(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with: gcp target add {name}")
    env = os.environ.copy()
    for key in (
        "GOOGLE_CLOUD_PROJECT",
        "INSTANCE_NAME",
        "MYSQL_USER",
        "MYSQL_PWD",
        "MYSQL_DATABASE",
    ):
        env.pop(key, None)
    env["LOCATION"] = read_target(path).region
    command = [
        "docker",
        "compose",
        "-p",
        f"dev-gcp-{name}",
        "--env-file",
        str(path),
        "-f",
        "compose.sql.yaml",
    ]
    return command, env


def exec_compose(*args: str) -> Never:
    command, env = compose()
    execute(*command, *args, env=env)


@app.command()
def proxy() -> None:
    """Restart the Cloud SQL proxy for the selected target."""
    exec_compose("up", "-d", "--force-recreate", "proxy-sql")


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
    exec_compose("run", "--rm", "-q", "mysql8" if mysql8 else "mysql")


@app.command()
def adminer() -> None:
    """Restart Adminer and print its URL on the host."""
    command, env = compose()
    subprocess.run(
        [*command, "up", "-d", "--wait", "--force-recreate", "adminer"],
        env=env,
        check=True,
    )
    address = subprocess.check_output(
        [*command, "port", "adminer", "8080"], env=env, text=True
    )
    print(f"Adminer: http://{address.rstrip()}/")


@app.command()
def schemaspy() -> None:
    """Generate a SchemaSpy report in .docker/schemaspy/<target>."""
    exec_compose("run", "--rm", "schemaspy")


@app.command()
def backup(
    description: Annotated[
        list[str] | None, typer.Option(callback=single_value, metavar="TEXT")
    ] = None,
    location: Annotated[
        list[str] | None,
        typer.Option(
            callback=single_value, metavar="LOCATION", help="Where to store the backup."
        ),
    ] = None,
) -> None:
    """Back up the selected instance and wait for completion."""
    args = []
    if description:
        args.append(f"--description={description[0]}")
    if location:
        args.append(f"--location={location[0]}")
    create_backup(*args)


@app.command()
def upgrade_check(
    args: Annotated[
        list[str] | None,
        typer.Argument(
            help="Pass MySQL Shell options after --, e.g. gcp sql upgrade-check -- --help."
        ),
    ] = None,
) -> None:
    """Save the MySQL Shell upgrade report in upgrade-check.<target>.txt."""
    command, env = compose()
    save_report(
        [
            *command,
            "run",
            "--rm",
            "-q",
            "-T",
            "mysql",
            "bash",
            "container/mysql.sh",
            "upgrade-check",
            *(args or []),
        ],
        env,
        Path(f"upgrade-check.{env['GCP_TARGET']}.txt"),
    )


@app.command()
def down() -> None:
    """Stop the selected target's SQL services and keep shared credentials."""
    exec_compose("down")
