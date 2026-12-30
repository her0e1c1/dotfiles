import os
from pathlib import Path
from typing import Annotated

import typer

from . import audit, billing, resources, sql, status, target, trigger
from .runner import ROOT, fail, invoke, run, worker, worker_command

app = typer.Typer(
    name="gcp",
    context_settings={"help_option_names": ["-h", "--help"]},
    pretty_exceptions_enable=False,
)


@app.callback(invoke_without_command=True)
def main(ctx: typer.Context):
    """Manage Google Cloud projects, clusters and databases using Docker."""
    if ctx.invoked_subcommand is None:
        typer.echo(ctx.get_help())


app.add_typer(target.app, name="target")
app.command()(target.use)
app.command()(status.status)
app.command()(audit.audit)
app.command()(resources.resources)
app.command()(billing.setup)
app.command()(billing.billing)
app.add_typer(trigger.app, name="trigger")
app.command()(trigger.build_trigger)
app.command()(sql.sql_proxy)
app.command()(sql.sql_mysql_client)
app.command()(sql.sql_adminer)
app.command()(sql.sql_schemaspy)
app.command()(sql.sql_backup)
app.command(context_settings={"ignore_unknown_options": True})(sql.sql_upgrade_check)
app.command()(sql.sql_down)


@app.command("login_adc")
def login_adc():
    """Set shared application default credentials for the Cloud SQL proxy."""
    run("gcloud", "auth", "application-default", "login", "--no-launch-browser")


@app.command()
def login(adc: Annotated[bool, typer.Option("--adc", help="Then run login_adc.")] = False):
    """Sign in to the gcloud CLI shared by all targets."""
    run("gcloud", "auth", "login", "--no-launch-browser")
    if adc:
        login_adc()


@app.command()
def reset_credentials():
    """Delete shared CLI, application and Kubernetes credentials after stopping all targets."""
    users = invoke(
        "docker",
        "ps",
        "--all",
        "--quiet",
        "--filter",
        "volume=gcloud_config",
        "--filter",
        "volume=kube_config",
        capture=True,
    )
    if users.stdout.strip():
        fail(
            "Credentials are in use. Exit CLI sessions and run 'gcp sql-down' for each active target.",
            1,
        )
    invoke("docker", "compose", "-p", "gcp", "-f", "compose.yaml", "down", "-v", cwd=ROOT)


@app.command()
def dev():
    """Open Bash in the gcloud container in the current directory."""
    run("bash", cwd=Path.cwd())


@app.command()
def gke():
    """Fetch credentials for the target's GKE cluster."""
    worker("gke", "auth")


@app.command()
def gke_network(
    dry_run: Annotated[
        bool, typer.Option("--dry-run", help="Preview changes without saving them.")
    ] = False,
):
    """Authorize the current public IP for the GKE control plane."""
    worker("gke", "network", *(["--dry-run"] if dry_run else []))


@app.command()
def port_forward(
    resource: Annotated[str, typer.Argument(help="Pod or service, such as svc/web.")],
    port: Annotated[str, typer.Argument(help="LOCAL:REMOTE or PORT, such as 8080:80.")],
    namespace: Annotated[str | None, typer.Option("-n", "--namespace")] = None,
    context: str | None = None,
):
    """Forward a loopback port on the host to a pod or service until Ctrl-C."""
    local = port.split(":")[0]
    if not local.isascii() or not local.isdecimal() or not 0 < int(local) <= 65535:
        fail("Specify a local port between 1 and 65535.")
    args = ["--publish", local, "kubectl", "port-forward", "--address", "0.0.0.0"]
    if namespace:
        args.extend(["--namespace", namespace])
    if context:
        args.extend(["--context", context])
    typer.echo(f"port-forward: open 127.0.0.1:{local} on the host.", err=True)
    os.execv(ROOT / "run.sh", ["run.sh", *args, resource, port])


@app.command()
def pubsub_listen(topic: Annotated[str, typer.Argument(help="Topic ID or full name.")]):
    """Print messages published to a Pub/Sub topic until stopped."""
    os.chdir(ROOT)
    os.execv(ROOT / "run.sh", ["run.sh", *worker_command("pubsub", topic)])
