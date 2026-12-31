import subprocess
from typing import Annotated

import typer

from gcp_cli.compose import cloud, exec_cloud
from gcp_cli.runner import execute, fail

app = typer.Typer()


@app.callback(invoke_without_command=True)
def auth(ctx: typer.Context) -> None:
    """Sign in interactively to gcloud for all targets. Use gcp login --adc for ADC too."""
    if ctx.invoked_subcommand is None:
        login()


def login(
    adc: Annotated[
        int,
        typer.Option(
            "--adc",
            count=True,
            show_default=False,
            help="Also set application default credentials for the Cloud SQL proxy.",
        ),
    ] = 0,
    adc_only: Annotated[
        int,
        typer.Option(
            "--adc-only",
            count=True,
            show_default=False,
            help="Set only the application default credentials.",
        ),
    ] = 0,
) -> None:
    """Sign in to the gcloud CLI shared by all targets."""
    if adc + adc_only > 1:
        raise typer.BadParameter("Pass at most one of --adc and --adc-only.")
    auth = ["gcloud", "auth"]
    options = ["login", "--no-launch-browser"]
    if adc:
        subprocess.run(cloud(*auth, *options), check=True)
    if adc or adc_only:
        exec_cloud(*auth, "application-default", *options)
    exec_cloud(*auth, *options)


@app.command()
def reset() -> None:
    """Delete the shared gcloud, application and Kubernetes credentials.

    Exit CLI sessions and run gcp sql down for each active target first.
    """
    users = subprocess.check_output(
        [
            "docker",
            "ps",
            "--all",
            "--quiet",
            "--filter",
            "volume=gcloud_config",
            "--filter",
            "volume=kube_config",
        ]
    )
    if users.strip():
        fail(
            "Credentials are in use. Exit CLI sessions and run 'gcp sql down' for each active target.",
            code=1,
        )
    execute("docker", "compose", "-p", "gcp", "-f", "compose.yaml", "down", "-v")
