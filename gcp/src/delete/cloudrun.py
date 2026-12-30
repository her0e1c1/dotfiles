#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import os
import re

from guard import Batch, die, gcloud

REGION = r"[a-z]+(-[a-z]+)+[0-9]+"
SERVICE_ID = r"[a-z]([a-z0-9-]{0,47}[a-z0-9])?"
JOB_ID = r"[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?"


def list_resources(
    batch: Batch,
    kind: str,
    fields: str,
    multi_regions: dict[str, list[str]] | None = None,
) -> list[tuple[str, str]]:
    rows = batch.list_all_locations(
        "Cloud Run",
        f'get[separator="|"](metadata.namespace,metadata.name,{fields})',
        "run",
        kind,
        "list",
    )
    resources = []
    seen = set()
    for row in rows:
        namespace, _, rest = row.partition("|")
        name, _, rest = rest.partition("|")
        location, _, parent = rest.partition("|")
        if namespace not in (batch.number, batch.target.project) or not re.fullmatch(
            JOB_ID if kind == "jobs" else SERVICE_ID, name
        ):
            die(
                f"Unexpected Cloud Run resource in {kind} for {batch.target.project}: {namespace}/{name}. Nothing deleted."
            )
        if kind == "multi-region-services":
            if not re.fullmatch(f"{REGION}(,{REGION})*", location):
                die(f"Invalid Cloud Run regions for {name}: {location}.")
            key = name
        else:
            if (
                multi_regions
                and name in multi_regions
                and (location == "global" or location in multi_regions[name])
            ):
                continue
            if not re.fullmatch(REGION, location):
                die(f"Invalid Cloud Run region for {name}: {location}.")
            if parent:
                die(
                    f"Could not verify the multi-region service for {location}/{name}. Nothing deleted."
                )
            key = f"{location}/{name}"
        if key in seen:
            die(f"Duplicate Cloud Run resource in {kind}: {key}. Nothing deleted.")
        seen.add(key)
        resources.append((location, name))
    return resources


batch = Batch.start()
os.environ.update(
    CLOUDSDK_RUN_PLATFORM="managed", CLOUDSDK_RUN_NAMESPACE=batch.target.project
)
multi = list_resources(
    batch, "multi-region-services", 'metadata.annotations."run.googleapis.com/regions"'
)
services = list_resources(
    batch,
    "services",
    'region,metadata.labels."run.googleapis.com/multi-region-id"',
    multi_regions={name: location.split(",") for location, name in multi},
)
jobs = list_resources(batch, "jobs", "region")

service_count = len(multi) + len(services)
print(f"Cloud Run services: {service_count}")
for location, name in multi:
    print(f"{location}/{name} (multi-region)")
for location, name in services:
    print(f"{location}/{name}")
print(f"Cloud Run jobs: {len(jobs)}")
for location, name in jobs:
    print(f"{location}/{name}")
print(
    "Deleting services removes all revisions. Deleting jobs stops all running executions."
)
batch.confirm(
    service_count + len(jobs),
    f"{service_count} Cloud Run services and {len(jobs)} jobs",
)

for _, name in multi:
    gcloud("run", "multi-region-services", "delete", name, *batch.scope, capture=False)
for kind, resources in (("services", services), ("jobs", jobs)):
    for location, name in resources:
        gcloud(
            "run",
            kind,
            "delete",
            name,
            f"--region={location}",
            *batch.scope,
            capture=False,
        )
