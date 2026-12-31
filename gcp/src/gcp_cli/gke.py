import json
import subprocess
import sys
from dataclasses import dataclass
from ipaddress import AddressValueError, IPv4Address
from pathlib import PurePosixPath

from gcp_cli.compose import cloud, json_output, output, run, settings
from gcp_cli.runner import fail


@dataclass(frozen=True)
class Cluster:
    project: str
    location: str
    name: str
    config: str

    @property
    def scope(self) -> list[str]:
        return ["--project", self.project, "--location", self.location]

    @property
    def identity(self) -> str:
        return f"{self.project}/{self.location}/{self.name}"

    @property
    def record(self) -> str:
        return (
            f"{self.config}/authorized-cidr/{self.project}_{self.location}_{self.name}"
        )

    @property
    def url(self) -> str:
        return (
            f"https://container.googleapis.com/v1/projects/{self.project}"
            f"/locations/{self.location}/clusters/{self.name}"
        )


def cluster_settings() -> Cluster:
    values = settings(
        "CLUSTER_NAME", "LOCATION", "CLOUDSDK_CORE_PROJECT", "CLOUDSDK_CONFIG"
    )
    for key, value in values.items():
        if not value:
            fail(f"{key} is required")
        if key != "CLOUDSDK_CONFIG" and "/" in value:
            fail(f"Invalid {key}")
    return Cluster(
        values["CLOUDSDK_CORE_PROJECT"],
        values["LOCATION"],
        values["CLUSTER_NAME"],
        values["CLOUDSDK_CONFIG"],
    )


def auth() -> None:
    cluster = cluster_settings()
    run(
        "gcloud",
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
        data = json_output(
            "gcloud",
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


def read_record(record: str) -> str:
    try:
        output("test", "!", "-f", record)
    except subprocess.CalledProcessError as error:
        if error.returncode != 1:
            raise
        return output("cat", record)
    return ""


def send_update(cluster: Cluster, request: dict, add: str) -> None:
    token = output("gcloud", "auth", "print-access-token")
    if not token or len(token.splitlines()) != 1:
        fail("Could not obtain a gcloud access token. Run gcp auth.", 1)
    response = subprocess.run(
        cloud(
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
        ),
        input=f"Authorization: Bearer {token}\n",
        stdout=subprocess.PIPE,
        text=True,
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

    repair = f"echo {add} >{cluster.record}" if add else f"rm -f {cluster.record}"
    try:
        result = json.loads(response.stdout)
        operation = result.get("name") if isinstance(result, dict) else None
        if not isinstance(operation, str) or not operation:
            raise ValueError
        output("gcloud", "container", "operations", "wait", operation, *cluster.scope)
    except (subprocess.CalledProcessError, ValueError):
        fail(
            f"The update of cluster {cluster.identity} failed or is still running. If it takes effect later, correct the record in `gcp dev`: {repair}",
            1,
        )


def update(cluster: Cluster, request: dict, add: str) -> None:
    record = cluster.record
    try:
        output("test", "!", "-d", record)
        output("mkdir", "-p", str(PurePosixPath(record).parent))
        temp = output("mktemp", f"{record}.XXXXXX")
    except subprocess.CalledProcessError:
        fail(
            f"Cannot write the record {record}. Cluster {cluster.identity} was not changed.",
            1,
        )
    try:
        if add:
            subprocess.run(
                cloud("tee", temp),
                input=f"{add}\n",
                text=True,
                stdout=subprocess.DEVNULL,
                check=True,
            )
        send_update(cluster, request, add)
        save_record(cluster, temp, add)
        if add:
            temp = ""
    finally:
        if temp:
            output("rm", "-f", temp)


def save_record(cluster: Cluster, temp: str, add: str) -> None:
    repair = f"echo {add} >{cluster.record}" if add else f"rm -f {cluster.record}"
    try:
        if add:
            output("mv", "-fT", temp, cluster.record)
        else:
            output("rm", "-f", cluster.record)
    except subprocess.CalledProcessError:
        fail(
            f"Cluster {cluster.identity} was updated, but {cluster.record} could not be saved. Repair that path, then correct the record in `gcp dev`: {repair}",
            1,
        )


def network(dry_run: bool = False) -> None:
    cluster = cluster_settings()
    current = public_cidr()
    previous = read_record(cluster.record)
    data = read_cluster(cluster)
    endpoints = data.get("controlPlaneEndpointsConfig") or {}
    ip_endpoints = endpoints.get("ipEndpointsConfig") or {}
    networks = ip_endpoints.get("authorizedNetworksConfig") or {}
    if not networks.get("enabled"):
        if not dry_run:
            output("rm", "-f", cluster.record)
        print(
            f"Authorized networks are disabled on cluster {cluster.identity}, so no IP address needs to be authorized. Nothing was changed."
        )
        return

    authorized = {block["cidrBlock"] for block in networks.get("cidrBlocks") or []}
    add = "" if current in authorized else current
    remove = previous if previous != current and previous in authorized else ""
    if not add and not remove:
        if previous != current and not dry_run:
            output("rm", "-f", cluster.record)
        print(f"{current} is already authorized on cluster {cluster.identity}")
        return
    if dry_run:
        print(f"Dry run for cluster {cluster.identity}")
        if add:
            print(f"Add {add}")
        if remove:
            print(f"Remove {remove}")
        return

    update(cluster, build_request(data["etag"], networks, add, remove), add)
    if remove:
        print(f"Removed {remove}, which this script authorized from a previous IP")
    if add:
        print(f"Authorized {add} on cluster {cluster.identity}")
