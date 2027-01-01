import json
import os
import subprocess
import sys
from dataclasses import dataclass
from ipaddress import AddressValueError, IPv4Address
from pathlib import Path
from typing import Annotated

import typer

from gcp_cli import compose
from gcp_cli.compose import gcloud, output, settings
from gcp_cli.options import single_value
from gcp_cli.runner import fail
from gcp_cli.target import save_setting, target_file

app = typer.Typer(help="Fetch cluster credentials, authorize an IP or forward a port.")


RECORD_KEY = "AUTHORIZED_CIDR"


@dataclass(frozen=True)
class Cluster:
    project: str
    location: str
    name: str
    recorded: str

    @property
    def scope(self) -> list[str]:
        return ["--project", self.project, "--location", self.location]

    @property
    def identity(self) -> str:
        return f"{self.project}/{self.location}/{self.name}"

    @property
    def url(self) -> str:
        return (
            f"https://container.googleapis.com/v1/projects/{self.project}"
            f"/locations/{self.location}/clusters/{self.name}"
        )


def cluster_settings() -> Cluster:
    values = settings("CLUSTER_NAME", "LOCATION", "CLOUDSDK_CORE_PROJECT", RECORD_KEY)
    recorded = values.pop(RECORD_KEY)
    for key, value in values.items():
        if not value:
            fail(f"{key} is required")
        if "/" in value:
            fail(f"Invalid {key}")
    return Cluster(
        values["CLOUDSDK_CORE_PROJECT"],
        values["LOCATION"],
        values["CLUSTER_NAME"],
        recorded,
    )


@app.command()
def auth() -> None:
    """Fetch credentials for the cluster at the configured LOCATION."""
    cluster = cluster_settings()
    gcloud.run(
        "container",
        "clusters",
        "get-credentials",
        cluster.name,
        *cluster.scope,
    )


def public_cidr() -> str:
    ip = output("curl", "-fsSL", "https://api.ipify.org")
    try:
        return f"{IPv4Address(ip)}/32"
    except AddressValueError:
        fail(f"Failed to detect a valid IPv4 address: {ip}", 1)


def read_cluster(cluster: Cluster) -> dict:
    try:
        data = gcloud.json(
            "container",
            "clusters",
            "describe",
            cluster.name,
            *cluster.scope,
            "--format=json(etag,controlPlaneEndpointsConfig.ipEndpointsConfig.authorizedNetworksConfig)",
        )
    except (subprocess.CalledProcessError, ValueError):
        fail(f"Failed to read the authorized networks of cluster {cluster.identity}", 1)
    if not isinstance(data, dict) or not data.get("etag"):
        fail("The cluster has no etag", 1)
    return data


def build_request(etag: str, networks: dict, add: str, remove: str) -> dict:
    blocks = networks.get("cidrBlocks") or []
    if remove:
        blocks = [block for block in blocks if block["cidrBlock"] != remove]
    if add:
        blocks.append({"cidrBlock": add})
    networks["cidrBlocks"] = blocks
    return {
        "update": {
            "etag": etag,
            "desiredControlPlaneEndpointsConfig": {
                "ipEndpointsConfig": {"authorizedNetworksConfig": networks},
            },
        }
    }


def send_update(cluster: Cluster, request: dict, repair: str) -> None:
    token = gcloud.output("auth", "print-access-token")
    if not token or len(token.splitlines()) != 1:
        fail("Could not obtain a gcloud access token. Run gcp auth.", 1)
    response = compose.invoke(
        "curl",
        "-sS",
        "--fail-with-body",
        "-X",
        "PUT",
        "--json",
        json.dumps(request, separators=(",", ":")),
        "-H",
        "@-",
        cluster.url,
        input=f"Authorization: Bearer {token}\n",
        stdout=subprocess.PIPE,
        check=False,
    )
    if response.returncode:
        print(response.stdout, file=sys.stderr)
        if '"ABORTED"' in response.stdout:
            fail(
                f"Cluster {cluster.identity} changed since it was read. Run again with --dry-run to review the proposed changes.",
                1,
            )
        fail(
            f"Failed to update the authorized networks of cluster {cluster.identity}", 1
        )

    try:
        result = json.loads(response.stdout)
        operation = result.get("name") if isinstance(result, dict) else None
        if not isinstance(operation, str) or not operation:
            raise ValueError
        gcloud.output("container", "operations", "wait", operation, *cluster.scope)
    except (subprocess.CalledProcessError, ValueError):
        fail(
            f"The update of cluster {cluster.identity} failed or is still running. If it takes effect later, {repair}",
            1,
        )


def save_record(path: Path, cidr: str, failure: str) -> None:
    try:
        save_setting(path, RECORD_KEY, cidr)
    except OSError as error:
        fail(f"{failure}: {error}", 1)


def update(cluster: Cluster, request: dict, add: str, path: Path) -> None:
    save_record(
        path,
        cluster.recorded,
        f"Cannot write {path}. Cluster {cluster.identity} was not changed",
    )
    repair = (
        f"set {RECORD_KEY}={add} in {path}"
        if add
        else f"remove {RECORD_KEY} from {path}"
    )
    send_update(cluster, request, repair)
    save_record(
        path,
        add,
        f"Cluster {cluster.identity} was updated, but {path} could not be saved. Repair it, then {repair}",
    )


def forget(path: Path) -> None:
    save_record(path, "", f"Cannot write {path}")


def authorize_public_ip(dry_run: bool = False) -> None:
    cluster = cluster_settings()
    path = target_file(os.getenv("GCP_TARGET", ""))
    current = public_cidr()
    previous = cluster.recorded
    data = read_cluster(cluster)
    endpoints = data.get("controlPlaneEndpointsConfig") or {}
    ip_endpoints = endpoints.get("ipEndpointsConfig") or {}
    networks = ip_endpoints.get("authorizedNetworksConfig") or {}
    if not networks.get("enabled"):
        if previous and not dry_run:
            forget(path)
        print(
            f"Authorized networks are disabled on cluster {cluster.identity}, so no IP address needs to be authorized. Nothing was changed."
        )
        return

    authorized = {block["cidrBlock"] for block in networks.get("cidrBlocks") or []}
    add = "" if current in authorized else current
    remove = previous if previous != current and previous in authorized else ""
    if not add and not remove:
        if previous and previous != current and not dry_run:
            forget(path)
        print(f"{current} is already authorized on cluster {cluster.identity}")
        return
    if dry_run:
        print(f"Dry run for cluster {cluster.identity}")
        if add:
            print(f"Add {add}")
        if remove:
            print(f"Remove {remove}")
        return

    update(cluster, build_request(data["etag"], networks, add, remove), add, path)
    if remove:
        print(f"Removed {remove}, which this script authorized from a previous IP")
    if add:
        print(f"Authorized {add} on cluster {cluster.identity}")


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
    authorize_public_ip(bool(dry_run))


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
    compose.exec_cloud(
        "kubectl",
        "port-forward",
        "--address",
        "0.0.0.0",
        *args,
        resource,
        port,
        publish=local_port,
    )
