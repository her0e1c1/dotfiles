#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import json
import os
import subprocess
import sys
from dataclasses import dataclass
from ipaddress import IPv4Address
from pathlib import Path
from tempfile import NamedTemporaryFile
from typing import Never

from common import check, required


@dataclass(frozen=True)
class Cluster:
    project: str
    location: str
    name: str

    @property
    def scope(self) -> list[str]:
        return ["--project", self.project, "--location", self.location]

    @property
    def path(self) -> str:
        return f"{self.project}/{self.location}/{self.name}"


@dataclass(frozen=True)
class Plan:
    add: str
    remove: str
    request: str


def public_cidr() -> str:
    result = subprocess.run(
        ["curl", "-fsSL", "https://api.ipify.org"],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    check(result)
    ip = result.stdout.rstrip("\n")
    try:
        return f"{IPv4Address(ip)}/32"
    except ValueError:
        raise SystemExit(f"Failed to detect a valid IPv4 address: {ip}") from None


def network_plan(cluster: Cluster, current: str, previous: str) -> Plan | None:
    result = subprocess.run(
        [
            "gcloud",
            "container",
            "clusters",
            "describe",
            cluster.name,
            *cluster.scope,
            "--format=json(etag,controlPlaneEndpointsConfig.ipEndpointsConfig.authorizedNetworksConfig)",
        ],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    if result.returncode:
        raise SystemExit(
            f"Failed to read the authorized networks of cluster {cluster.path}"
        )
    config = json.loads(result.stdout)
    if config.get("etag") is None:
        raise SystemExit("The cluster has no etag")
    endpoints = config.get("controlPlaneEndpointsConfig") or {}
    ip_endpoints = endpoints.get("ipEndpointsConfig") or {}
    networks = ip_endpoints.get("authorizedNetworksConfig") or {}
    if not networks.get("enabled"):
        return None

    blocks: list[dict[str, str]] = networks.get("cidrBlocks") or []
    authorized = {block["cidrBlock"] for block in blocks}
    add = "" if current in authorized else current
    remove = previous if previous != current and previous in authorized else ""
    if remove:
        blocks = [block for block in blocks if block["cidrBlock"] != remove]
    if add:
        blocks.append({"cidrBlock": add})

    networks["cidrBlocks"] = blocks
    update = {
        "etag": config["etag"],
        "desiredControlPlaneEndpointsConfig": {
            "ipEndpointsConfig": {"authorizedNetworksConfig": networks},
        },
    }
    return Plan(add, remove, json.dumps({"update": update}, separators=(",", ":")))


def record_error(record: Path, plan: Plan, message: str) -> Never:
    command = f"echo {plan.add} >{record}" if plan.add else f"rm -f {record}"
    raise SystemExit(f"{message} correct the record in `gcp dev`: {command}")


def update_cluster(cluster: Cluster, record: Path, plan: Plan) -> None:
    auth = subprocess.run(
        ["gcloud", "auth", "print-access-token"],
        check=False,
        stdout=subprocess.PIPE,
        text=True,
    )
    check(auth)
    token = auth.stdout.rstrip("\n")
    url = (
        f"https://container.googleapis.com/v1/projects/{cluster.project}"
        f"/locations/{cluster.location}/clusters/{cluster.name}"
    )
    result = subprocess.run(
        [
            "curl",
            "-sS",
            "--fail-with-body",
            "-X",
            "PUT",
            "--json",
            plan.request,
            "-H",
            "@-",
            url,
        ],
        check=False,
        input=f"Authorization: Bearer {token}\n",
        stdout=subprocess.PIPE,
        text=True,
    )
    if result.returncode:
        print(result.stdout.rstrip("\n"), file=sys.stderr)
        if '"ABORTED"' in result.stdout:
            raise SystemExit(
                f"Cluster {cluster.path} changed since it was read. Run again with --dry-run to review the proposed changes."
            )
        raise SystemExit(
            f"Failed to update the authorized networks of cluster {cluster.path}"
        )

    operation = json.loads(result.stdout)["name"]
    result = subprocess.run(
        ["gcloud", "container", "operations", "wait", operation, *cluster.scope],
        check=False,
        stdout=subprocess.DEVNULL,
    )
    if result.returncode:
        record_error(
            record,
            plan,
            f"The update of cluster {cluster.path} failed or is still running. If it takes effect later,",
        )


def apply(cluster: Cluster, record: Path, current: str, plan: Plan) -> None:
    temporary = None
    try:
        try:
            if record.is_dir():
                raise IsADirectoryError(record)
            record.parent.mkdir(parents=True, exist_ok=True)
            with NamedTemporaryFile(
                mode="w", dir=record.parent, prefix=record.name + ".", delete=False
            ) as file:
                temporary = Path(file.name)
                file.write(f"{current}\n")
        except OSError:
            raise SystemExit(
                f"Cannot write the record {record}. Cluster {cluster.path} was not changed."
            ) from None

        update_cluster(cluster, record, plan)
        if plan.remove:
            print(
                f"Removed {plan.remove}, which this script authorized from a previous IP"
            )
        try:
            if plan.add:
                temporary.replace(record)
                print(f"Authorized {plan.add} on cluster {cluster.path}")
            else:
                record.unlink(missing_ok=True)
        except OSError:
            record_error(
                record,
                plan,
                f"Cluster {cluster.path} was updated, but {record} could not be saved. Repair that path, then",
            )
    finally:
        if temporary is not None:
            temporary.unlink(missing_ok=True)


def network(cluster: Cluster, dry_run: bool) -> None:
    record = (
        Path(required("CLOUDSDK_CONFIG"))
        / "authorized-cidr"
        / cluster.path.replace("/", "_")
    )
    current = public_cidr()
    previous = record.read_text().rstrip("\n") if record.is_file() else ""
    plan = network_plan(cluster, current, previous)
    if plan is None:
        if not dry_run:
            record.unlink(missing_ok=True)
        print(
            f"Authorized networks are disabled on cluster {cluster.path}, so no IP address needs to be authorized. Nothing was changed."
        )
    elif not plan.add and not plan.remove:
        if not dry_run and previous != current:
            record.unlink(missing_ok=True)
        print(f"{current} is already authorized on cluster {cluster.path}")
    elif dry_run:
        print(f"Dry run for cluster {cluster.path}")
        if plan.add:
            print(f"Add {plan.add}")
        if plan.remove:
            print(f"Remove {plan.remove}")
    else:
        apply(cluster, record, current, plan)


def main(args: list[str]) -> None:
    if args not in (["auth"], ["network"], ["network", "--dry-run"]):
        print("Usage: gke.py auth | network [--dry-run]", file=sys.stderr)
        raise SystemExit(2)
    name = required("CLUSTER_NAME")
    location = required("LOCATION")
    cluster = Cluster(required("CLOUDSDK_CORE_PROJECT"), location, name)
    if args == ["auth"]:
        os.execvp(
            "gcloud",
            [
                "gcloud",
                "container",
                "clusters",
                "get-credentials",
                name,
                *cluster.scope,
            ],
        )
    network(cluster, "--dry-run" in args)


if __name__ == "__main__":
    main(sys.argv[1:])
