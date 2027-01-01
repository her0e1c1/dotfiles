import os
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Annotated, Never, TypedDict

import typer

from gcp_cli.compose import compose_services, gcloud, settings
from gcp_cli.options import single_value
from gcp_cli.runner import execute, fail
from gcp_cli.target import read_target, target_environment, target_file

app = typer.Typer(help="Manage Cloud SQL clients, backups and local services.")


def create_backup(description: str | None = None, location: str | None = None) -> None:
    values = settings("CLOUDSDK_CORE_PROJECT", "INSTANCE_NAME")
    for key, value in values.items():
        if not value:
            fail(f"{key} is required")
    project = values["CLOUDSDK_CORE_PROJECT"]
    instance = values["INSTANCE_NAME"]
    options = []
    if description:
        options.append(f"--description={description}")
    if location:
        options.append(f"--location={location}")

    print(f"Backing up Cloud SQL instance {project}/{instance}", file=sys.stderr)
    operation = gcloud.output(
        "sql",
        "backups",
        "create",
        f"--project={project}",
        f"--instance={instance}",
        "--async",
        "--format=value(name)",
        *options,
    )
    if not operation:
        fail(
            f"No operation ID returned. Check backups for {project}/{instance} before retrying.",
            1,
        )
    try:
        gcloud.run(
            "sql",
            "operations",
            "wait",
            operation,
            f"--project={project}",
            "--timeout=3600",
        )
    except subprocess.CalledProcessError:
        try:
            status = gcloud.output(
                "sql",
                "operations",
                "describe",
                operation,
                f"--project={project}",
                "--format=value(status)",
            )
        except subprocess.CalledProcessError:
            status = "unknown"
        fail(
            f"Backup operation {operation} did not finish successfully. Last status: {status}",
            1,
        )


class MySQL(TypedDict):
    command: list[str]
    environment: dict[str, str]


def compose() -> tuple[list[str], dict[str, str]]:
    name = os.getenv("GCP_TARGET", "")
    path = target_file(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with: gcp target add {name}")
    env = target_environment()
    env["GCP_SQL_REGION"] = read_target(path).region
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


def mysql_config(service: str) -> tuple[list[str], dict[str, str], MySQL]:
    command, env = compose()
    config = subprocess.check_output([*command, "config", "--format", "json"], env=env)
    mysql = compose_services(config)[service]
    for key in ("MYSQL_USER", "MYSQL_PWD"):
        if not mysql["environment"].get(key):
            fail(f"{key} is required in the target file.", 1)
    return [*command, "run", "--rm", "-q"], env, mysql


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
    service = "mysql8" if mysql8 else "mysql"
    command, env, mysql = mysql_config(service)
    settings = mysql["environment"]
    args = [
        *mysql["command"],
        "--protocol=TCP",
        "-h",
        settings["MYSQL_HOST"],
        "-P",
        settings["MYSQL_PORT"],
        "-u",
        settings["MYSQL_USER"],
    ]
    if database := settings.get("MYSQL_DATABASE"):
        args.append(database)
    execute(*command, service, *args, env=env)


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
    create_backup(
        description[0] if description else None, location[0] if location else None
    )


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
    command, env, mysql = mysql_config("mysql")
    settings = mysql["environment"]
    command.extend(
        [
            "-T",
            "mysql",
            "mysqlsh",
            "--mysql",
            f"--host={settings['MYSQL_HOST']}",
            f"--port={settings['MYSQL_PORT']}",
            f"--user={settings['MYSQL_USER']}",
            "--passwords-from-stdin",
            "--get-server-public-key",
            "--",
            "util",
            "check-for-server-upgrade",
            *(args or []),
        ]
    )
    output = Path(f"upgrade-check.{env['GCP_TARGET']}.txt")
    with tempfile.TemporaryDirectory(dir=".", prefix=f"{output.name}.") as directory:
        report = Path(directory) / "report"
        with (
            report.open("wb") as file,
            subprocess.Popen(
                command, env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE
            ) as process,
        ):
            assert process.stdin is not None and process.stdout is not None
            process.stdin.write((settings["MYSQL_PWD"] + "\n").encode())
            process.stdin.close()
            while chunk := os.read(process.stdout.fileno(), 65536):
                file.write(chunk)
                sys.stdout.buffer.write(chunk)
                sys.stdout.buffer.flush()
            if code := process.wait():
                raise subprocess.CalledProcessError(code, command)
        report.replace(output)


@app.command()
def down() -> None:
    """Stop the selected target's SQL services and keep shared credentials."""
    exec_compose("down")
