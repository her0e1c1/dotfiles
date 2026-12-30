import json
import re
from collections import Counter
from itertools import groupby
from operator import attrgetter
from typing import Annotated, NamedTuple

import typer

from .config import current_project
from .display import display, table
from .runner import fail, run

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


def search(project, service, show_all):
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
    if service:
        domain = service if "." in service else service + ".googleapis.com"
        command.append(f"--asset-types=^{re.escape(domain)}/.*")
    elif not show_all:
        types = [
            f"{service}.googleapis.com/{kind}"
            for service, (_, kinds) in SERVICES.items()
            for kind in kinds.split()
        ]
        command.append("--asset-types=" + ",".join(types))

    return json.loads(run(*command, capture=True).stdout)


def resource(asset):
    domain, kind = asset["assetType"].split("/", 1)
    full_name = asset["name"]
    name = asset.get("displayName") or full_name.rsplit("/", 1)[-1]
    return Resource(
        domain.removesuffix(".googleapis.com"),
        kind,
        asset.get("location") or "-",
        display(name),
        asset.get("state") or "-",
        full_name,
    )


def summary(resources):
    rows = [("RESOURCE", "COUNT", "LOCATION", "NAMES")]
    services = 0
    for service, assets in groupby(resources, attrgetter("service")):
        services += 1
        title = f"{SERVICES[service][0]} ({service})" if service in SERVICES else service
        rows.append((title, "", "", ""))
        for (kind, location), group in groupby(assets, attrgetter("kind", "location")):
            names = [asset.name for asset in group]
            sample = ", ".join(names[:3])
            if len(names) > 3:
                sample += f", +{len(names) - 3}"
            rows.append(("  " + kind, str(len(names)), location, sample))
    typer.echo(table(rows), nl=False)
    count = len(resources)
    print(
        f"\n{services} service{'s' if services != 1 else ''}, "
        f"{count} resource{'s' if count != 1 else ''}"
    )


def details(resources, service):
    if not resources:
        print(f"No resources found for {service}.")
        return
    key = attrgetter("kind", "location", "name")
    counts = Counter(map(key, resources))
    rows = [("TYPE", "NAME", "LOCATION", "STATE")]
    for asset in resources:
        name = asset.full_name if counts[key(asset)] > 1 else asset.name
        rows.append((asset.kind, name, asset.location, asset.state))
    typer.echo(table(rows), nl=False)


def resources(
    show_all: Annotated[
        bool,
        typer.Option(
            "--all", help="Include revisions, Kubernetes objects and every searchable type."
        ),
    ] = False,
    service: Annotated[
        str | None, typer.Option(help="List resources for one service key or domain.")
    ] = None,
):
    """Summarize project resources across locations. Enable Cloud Asset with gcp setup resources."""
    if show_all and service is not None:
        fail("Pass either --all or --service.")
    if service is not None and not re.fullmatch(r"[a-z][a-z0-9-]*(\.[a-z0-9-]+)*", service):
        fail("Use a service key such as compute or run.")
    project = current_project()
    assets = sorted(map(resource, search(project, service, show_all)))
    print(f"Project  {project}\n")
    if service:
        details(assets, service)
    else:
        summary(assets)
        if not assets and not show_all:
            print("Run gcp resources --all to search every supported type.")
