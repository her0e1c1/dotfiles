import sys
from typing import Annotated

import typer

from gcp_cli.options import Command
from gcp_cli.runner import execute

app = typer.Typer(help="Fetch cluster credentials, authorize an IP or forward a port.")


@app.command()
def auth() -> None:
    """Fetch credentials for the cluster at the configured LOCATION."""
    execute("./run.sh", "bash", "container/gke.sh", "auth")


@app.command()
def network(
    dry_run: Annotated[
        int,
        typer.Option(
            "--dry-run",
            count=True,
            show_default=False,
            help="Preview changes to GKE and the local IP record.",
        ),
    ] = 0,
) -> None:
    """Authorize the current public IP for the GKE control plane."""
    if dry_run > 1:
        raise typer.BadParameter("Pass --dry-run only once.")
    args = ["--dry-run"] if dry_run else []
    execute("./run.sh", "bash", "container/gke.sh", "network", *args)


@app.command(cls=Command)
def port_forward(
    resource: Annotated[str, typer.Argument(help="Pod or service, e.g. svc/web.")],
    port: Annotated[
        str,
        typer.Argument(metavar="[LOCAL:]REMOTE", help="Port mapping, e.g. 8080:80."),
    ],
    namespace: Annotated[str | None, typer.Option("-n", "--namespace")] = None,
    context: Annotated[str | None, typer.Option()] = None,
) -> None:
    """Forward a host loopback port to a pod or service until Ctrl-C."""
    local_port = port.partition(":")[0]
    if (
        not resource
        or resource.startswith("-")
        or not local_port.isascii()
        or not local_port.isdigit()
    ):
        raise typer.BadParameter("Provide a resource and a numeric local port.")
    if namespace == "" or context == "":
        raise typer.BadParameter("Namespace and context cannot be empty.")
    args = []
    if namespace is not None:
        args.extend(["--namespace", namespace])
    if context is not None:
        args.extend(["--context", context])
    print(f"port-forward: open 127.0.0.1:{local_port} on the host.", file=sys.stderr)
    execute(
        "./run.sh",
        "--publish",
        local_port,
        "kubectl",
        "port-forward",
        "--address",
        "0.0.0.0",
        *args,
        resource,
        port,
    )
