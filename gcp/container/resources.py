#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import argparse
import json
import os
import re
import subprocess
from collections import Counter
from itertools import groupby
from operator import attrgetter
from typing import NamedTuple

SERVICES = {
    "compute": (
        "Compute Engine",
        "Instance Disk Snapshot Address Network Subnetwork ForwardingRule Router",
    ),
    "container": ("GKE", "Cluster NodePool"),
    "run": ("Cloud Run", "Service Job"),
    "sqladmin": ("Cloud SQL", "Instance"),
    "redis": ("Memorystore", "Instance Cluster"),
    "storage": ("Cloud Storage", "Bucket"),
    "bigquery": ("BigQuery", "Dataset"),
    "pubsub": ("Pub/Sub", "Topic Subscription"),
    "artifactregistry": ("Artifact Registry", "Repository"),
    "cloudscheduler": ("Cloud Scheduler", "Job"),
    "cloudtasks": ("Cloud Tasks", "Queue"),
    "secretmanager": ("Secret Manager", "Secret"),
}


class Resource(NamedTuple):
    service: str
    kind: str
    location: str
    name: str
    state: str
    full_name: str


def search(project: str, args: argparse.Namespace) -> list[dict[str, str]]:
    command = [
        "gcloud",
        "asset",
        "search-all-resources",
        f"--scope=projects/{project}",
        "--read-mask=assetType,displayName,name,location,state",
        "--format=json",
        "--quiet",
        "--page-size=500",
    ]
    if args.service:
        domain = (
            args.service if "." in args.service else args.service + ".googleapis.com"
        )
        command.append(f"--asset-types=^{re.escape(domain)}/.*")
    elif not args.all:
        types = [
            f"{service}.googleapis.com/{kind}"
            for service, (_, kinds) in SERVICES.items()
            for kind in kinds.split()
        ]
        command.append("--asset-types=" + ",".join(types))

    result = subprocess.run(command, stdout=subprocess.PIPE, check=False)
    if result.returncode:
        raise SystemExit(result.returncode)
    return json.loads(result.stdout)


def resource(asset: dict[str, str]) -> Resource:
    domain, kind = asset["assetType"].split("/", 1)
    full_name = asset["name"]
    name = asset.get("displayName") or full_name.rsplit("/", 1)[-1]
    return Resource(
        domain.removesuffix(".googleapis.com"),
        kind,
        asset.get("location") or "-",
        "".join(c if c.isprintable() else " " for c in name),
        asset.get("state") or "-",
        full_name,
    )


def table(rows: list[tuple[str, str, str, str]]) -> None:
    widths = [max(map(len, column)) for column in zip(*rows, strict=True)]
    for row in rows:
        cells = (cell.ljust(width) for cell, width in zip(row, widths, strict=True))
        print("  ".join(cells).rstrip())


def summary(resources: list[Resource]) -> None:
    rows = [("RESOURCE", "COUNT", "LOCATION", "NAMES")]
    services = 0
    for service, assets in groupby(resources, attrgetter("service")):
        services += 1
        title = (
            f"{SERVICES[service][0]} ({service})" if service in SERVICES else service
        )
        rows.append((title, "", "", ""))
        for (kind, location), group in groupby(assets, attrgetter("kind", "location")):
            names = [asset.name for asset in group]
            sample = ", ".join(names[:3])
            if len(names) > 3:
                sample += f", +{len(names) - 3}"
            rows.append(("  " + kind, str(len(names)), location, sample))
    table(rows)
    count = len(resources)
    print(
        f"\n{services} service{'s' if services != 1 else ''}, "
        f"{count} resource{'s' if count != 1 else ''}"
    )


def details(resources: list[Resource], service: str) -> None:
    if not resources:
        print(f"No resources found for {service}.")
        return
    key = attrgetter("kind", "location", "name")
    counts = Counter(map(key, resources))
    rows = [("TYPE", "NAME", "LOCATION", "STATE")]
    for asset in resources:
        name = asset.full_name if counts[key(asset)] > 1 else asset.name
        rows.append((asset.kind, name, asset.location, asset.state))
    table(rows)


def main() -> None:
    parser = argparse.ArgumentParser(prog="gcp resources", allow_abbrev=False)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--all", action="store_true")
    mode.add_argument("--service")
    args = parser.parse_args()
    if args.service is not None and not re.fullmatch(
        r"[a-z][a-z0-9-]*(\.[a-z0-9-]+)*", args.service
    ):
        parser.error("use a service key such as compute or run")
    project = os.getenv("CLOUDSDK_CORE_PROJECT")
    if not project:
        parser.error("CLOUDSDK_CORE_PROJECT is required. Choose a target with gcp use.")

    resources = sorted(map(resource, search(project, args)))
    print(f"Project  {project}\n")
    if args.service:
        details(resources, args.service)
    else:
        summary(resources)
        if not resources and not args.all:
            print("Run gcp resources --all to search every supported type.")


if __name__ == "__main__":
    main()
