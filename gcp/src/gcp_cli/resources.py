import re
from collections import Counter
from itertools import groupby
from operator import attrgetter
from typing import NamedTuple

from gcp_cli.compose import active_project, json_output
from gcp_cli.runner import fail
from gcp_cli.table import format_table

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


def search(project: str, service: str | None, all_types: bool) -> list[dict[str, str]]:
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
    elif not all_types:
        types = [
            f"{key}.googleapis.com/{kind}"
            for key, (_, kinds) in SERVICES.items()
            for kind in kinds.split()
        ]
        command.append("--asset-types=" + ",".join(types))

    return json_output(*command)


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
    print(format_table(rows))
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
    print(format_table(rows))


def show_resources(service: str | None = None, all_types: bool = False) -> None:
    if service is not None and all_types:
        fail("Pass --all or a single --service.")
    if service is not None and not re.fullmatch(
        r"[a-z][a-z0-9-]*(\.[a-z0-9-]+)*", service
    ):
        fail("use a service key such as compute or run")
    project = active_project()

    resources = sorted(map(resource, search(project, service, all_types)))
    print(f"Project  {project}\n")
    if service:
        details(resources, service)
    else:
        summary(resources)
        if not resources and not all_types:
            print("Run gcp resources --all to search every supported type.")
