import json
import os
import shlex
import subprocess
import sys
from dataclasses import dataclass
from ipaddress import IPv4Address
from pathlib import Path
from tempfile import NamedTemporaryFile
from urllib.error import HTTPError
from urllib.request import Request, urlopen


def required(name):
    value = os.getenv(name)
    if not value:
        raise SystemExit(f"{name} is required")
    return value


@dataclass(frozen=True)
class Cluster:
    project: str
    location: str
    name: str

    def __str__(self):
        return f"{self.project}/{self.location}/{self.name}"

    @property
    def scope(self):
        return ["--project", self.project, "--location", self.location]

    def describe(self):
        result = subprocess.run(
            [
                "gcloud",
                "container",
                "clusters",
                "describe",
                self.name,
                *self.scope,
                "--format=json(etag,controlPlaneEndpointsConfig.ipEndpointsConfig.authorizedNetworksConfig)",
            ],
            stdout=subprocess.PIPE,
            check=False,
        )
        if result.returncode:
            raise SystemExit(f"Failed to read the authorized networks of cluster {self}")
        data = json.loads(result.stdout)
        if not data.get("etag"):
            raise SystemExit("The cluster has no etag")
        endpoints = data.get("controlPlaneEndpointsConfig", {}).get("ipEndpointsConfig", {})
        return data["etag"], endpoints.get("authorizedNetworksConfig") or {}

    def update(self, etag, networks):
        token = subprocess.check_output(["gcloud", "auth", "print-access-token"], text=True).strip()
        body = {
            "update": {
                "etag": etag,
                "desiredControlPlaneEndpointsConfig": {
                    "ipEndpointsConfig": {"authorizedNetworksConfig": networks}
                },
            }
        }
        request = Request(
            f"https://container.googleapis.com/v1/projects/{self.project}/locations/{self.location}/clusters/{self.name}",
            method="PUT",
            data=json.dumps(body).encode(),
            headers={"Content-Type": "application/json", "Authorization": f"Bearer {token}"},
        )
        try:
            with urlopen(request, timeout=60) as response:
                return json.load(response).get("name")
        except HTTPError as error:
            details = error.read().decode(errors="replace")
            print(details, file=sys.stderr)
            if '"ABORTED"' in details:
                raise SystemExit(
                    f"Cluster {self} changed since it was read. Run again with --dry-run to review the proposed changes."
                ) from None
            raise SystemExit(
                f"Failed to update the authorized networks of cluster {self}"
            ) from None


def apply_change(cluster, etag, networks, record, current, present):
    temporary = None
    try:
        try:
            record.parent.mkdir(parents=True, exist_ok=True)
            if record.is_dir():
                raise IsADirectoryError(record)
            with NamedTemporaryFile(mode="w", dir=record.parent, delete=False) as file:
                temporary = Path(file.name)
                print(current, file=file)
        except OSError:
            raise SystemExit(
                f"Cannot write the record {record}. Cluster {cluster} was not changed."
            ) from None

        path = shlex.quote(str(record))
        command = f"rm -f {path}" if present else f"echo {current} >{path}"
        repair = f"correct the record in `gcp dev`: {command}"
        operation = cluster.update(etag, networks)
        if (
            not operation
            or subprocess.run(
                ["gcloud", "container", "operations", "wait", operation, *cluster.scope],
                check=False,
                stdout=subprocess.DEVNULL,
            ).returncode
        ):
            raise SystemExit(
                f"The update of cluster {cluster} failed or is still running. If it takes effect later, {repair}"
            )
        try:
            if present:
                record.unlink(missing_ok=True)
            else:
                temporary.replace(record)
        except OSError:
            raise SystemExit(
                f"Cluster {cluster} was updated, but {record} could not be saved. Repair that path, then {repair}"
            ) from None
    finally:
        if temporary:
            temporary.unlink(missing_ok=True)


def authorize(cluster, dry_run):
    record = Path(required("CLOUDSDK_CONFIG")) / "authorized-cidr" / str(cluster).replace("/", "_")
    previous = record.read_text().strip() if record.is_file() else None
    with urlopen("https://api.ipify.org", timeout=15) as response:
        ip = response.read().decode().strip()
    try:
        current = f"{IPv4Address(ip)}/32"
    except ValueError:
        raise SystemExit(f"Failed to detect a valid IPv4 address: {ip}") from None
    etag, networks = cluster.describe()
    if not networks.get("enabled"):
        if not dry_run:
            record.unlink(missing_ok=True)
        print(
            f"Authorized networks are disabled on cluster {cluster}, so no IP address needs to be authorized. Nothing was changed."
        )
        return
    blocks = networks.get("cidrBlocks") or []
    cidrs = {block["cidrBlock"] for block in blocks}
    present = current in cidrs
    removed = previous != current and previous in cidrs
    if present and not removed:
        if not dry_run and previous != current:
            record.unlink(missing_ok=True)
        print(f"{current} is already authorized on cluster {cluster}")
        return
    if dry_run:
        print(f"Dry run for cluster {cluster}")
        if not present:
            print(f"Add {current}")
        if removed:
            print(f"Remove {previous}")
        return
    if removed:
        blocks = [block for block in blocks if block["cidrBlock"] != previous]
    if not present:
        blocks.append({"cidrBlock": current})
    networks["cidrBlocks"] = blocks
    apply_change(cluster, etag, networks, record, current, present)
    if removed:
        print(f"Removed {previous}, which this script authorized from a previous IP")
    if not present:
        print(f"Authorized {current} on cluster {cluster}")


def main(args):
    if args not in (["auth"], ["network"], ["network", "--dry-run"]):
        raise SystemExit(2)
    cluster = Cluster(
        required("CLOUDSDK_CORE_PROJECT"), required("GKE_LOCATION"), required("CLUSTER_NAME")
    )
    if any(
        "/" in part or part in (".", "..")
        for part in (cluster.project, cluster.location, cluster.name)
    ):
        raise SystemExit("Invalid cluster project, location or name")
    if args == ["auth"]:
        subprocess.run(
            ["gcloud", "container", "clusters", "get-credentials", cluster.name, *cluster.scope],
            check=True,
        )
    else:
        authorize(cluster, "--dry-run" in args)


if __name__ == "__main__":
    try:
        main(sys.argv[1:])
    except subprocess.CalledProcessError as error:
        sys.exit(error.returncode)
    except (OSError, ValueError) as error:
        sys.exit(str(error))
