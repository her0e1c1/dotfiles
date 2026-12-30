import sys
from typing import Annotated

import typer

from gcp_cli.compose import exec_cloud
from gcp_cli.options import single_value

app = typer.Typer(help="Fetch cluster credentials, authorize an IP or forward a port.")


@app.command()
def auth() -> None:
    """Fetch credentials for the cluster at the configured LOCATION."""
    exec_cloud("src/container/gke.py", "auth")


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
    exec_cloud("src/container/gke.py", "network", *args)


@app.command()
def port_forward(
    resource: Annotated[str, typer.Argument(help="Pod or service, e.g. svc/web.")],
    port: Annotated[
        str,
        typer.Argument(metavar="[LOCAL:]REMOTE", help="Port mapping, e.g. 8080:80."),
    ],
    namespace: Annotated[
        list[str] | None,
        typer.Option("-n", "--namespace", callback=single_value, metavar="NAMESPACE"),
    ] = None,
    context: Annotated[
        list[str] | None, typer.Option(callback=single_value, metavar="CONTEXT")
    ] = None,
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
    args = []
    if namespace:
        args.extend(["--namespace", namespace[0]])
    if context:
        args.extend(["--context", context[0]])
    print(f"port-forward: open 127.0.0.1:{local_port} on the host.", file=sys.stderr)
    exec_cloud(
        "kubectl",
        "port-forward",
        "--address",
        "0.0.0.0",
        *args,
        resource,
        port,
        publish=local_port,
    )
