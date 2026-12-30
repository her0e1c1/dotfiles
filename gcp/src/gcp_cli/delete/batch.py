from __future__ import annotations

import re

from gcp_cli.compose import output, run
from gcp_cli.delete.guard import Scope, stop


def artifacts(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    names = scope.locations(
        "Artifact Registry",
        "get(name)",
        "gcloud",
        "artifacts",
        "repositories",
        "list",
        "--location=all",
    )
    repositories = []
    for name in names:
        parts = name.split("/")
        location = parts[3] if len(parts) > 3 else ""
        if not re.fullmatch(r"[a-z0-9]+(-[a-z0-9]+)*", location):
            stop(f"Invalid Artifact Registry location in {name}.")
        identifier = scope.resource(
            name, number, f"locations/{location}/repositories", r"[a-z0-9][a-z0-9._-]*"
        )
        repositories.append((identifier, location))
    description = f"{len(names)} Artifact Registry repositories"
    print(f"Artifact Registry repositories: {len(names)}")
    for name in names:
        print(name)
    print(
        "Deleting repositories removes their stored artifacts and breaks references to them."
    )
    scope.batch(len(names), description)
    for identifier, location in repositories:
        run(
            "gcloud",
            "artifacts",
            "repositories",
            "delete",
            identifier,
            f"--location={location}",
            *scope.flags,
        )


def pubsub(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    resources = {}
    for kind in ("subscriptions", "topics"):
        names = output(
            "gcloud", "pubsub", kind, "list", *scope.flags, "--format=get(name)"
        ).splitlines()
        resources[kind] = [
            scope.resource(name, number, kind, r"[a-zA-Z][a-zA-Z0-9._~%+-]*")
            for name in names
        ]
        print(f"Pub/Sub {kind}: {len(names)}")
        for name in names:
            print(name)
    print(
        "Deleting subscriptions discards their backlog. Deleting topics detaches remaining subscriptions, including those in other projects."
    )
    subscriptions = len(resources["subscriptions"])
    topics = len(resources["topics"])
    scope.batch(
        subscriptions + topics,
        f"{subscriptions} Pub/Sub subscriptions and {topics} topics",
    )
    for kind, identifiers in resources.items():
        for identifier in identifiers:
            run("gcloud", "pubsub", kind, "delete", identifier, *scope.flags)


def secret_args(scope: Scope, location: str, *action: str) -> tuple[str, ...]:
    endpoint = "https://secretmanager.googleapis.com/"
    flags = scope.flags
    if location != "global":
        endpoint = f"https://secretmanager.{location}.rep.googleapis.com/"
        flags += (f"--location={location}",)
    return (
        "env",
        f"CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER={endpoint}",
        "gcloud",
        "secrets",
        *action,
        *flags,
    )


def secretmanager(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    regions = output(
        *secret_args(scope, "global", "locations", "list"), "--format=get(locationId)"
    ).splitlines()
    if not regions:
        stop("Could not determine Secret Manager locations.")
    locations = sorted(set(regions) | {"global", "us", "eu", "ca", "in"})
    secrets = []
    for location in locations:
        if not re.fullmatch("[a-z]+(-[a-z0-9]+)*", location):
            stop(f"Invalid Secret Manager location: {location}.")
        if location == "europe-north1":
            continue
        collection = (
            "secrets" if location == "global" else f"locations/{location}/secrets"
        )
        listing = output(
            *secret_args(scope, location, "list"), "--format=get(name,etag)"
        )
        for row in listing.splitlines():
            name, _, etag = row.partition("\t")
            identifier = scope.resource(name, number, collection, "[a-zA-Z0-9_-]+")
            if not etag or "\t" in etag:
                stop(f"Could not verify the ETag for {name}.")
            secrets.append((name, identifier, location, etag))
    print(f"Secret Manager secrets: {len(secrets)}")
    for name, *_ in secrets:
        print(name)
    print("Deleting a secret permanently destroys all of its versions.")
    scope.batch(
        len(secrets), f"{len(secrets)} Secret Manager secrets and all their versions"
    )
    for _, identifier, location, etag in secrets:
        run(*secret_args(scope, location, "delete"), f"--etag={etag}", "--", identifier)


def run_resources(
    scope: Scope,
    number: str,
    kind: str,
    fields: str,
    multi_regions: dict[str, list[str]],
) -> list[tuple[str, str]]:
    platform = (
        "CLOUDSDK_RUN_PLATFORM=managed",
        f"CLOUDSDK_RUN_NAMESPACE={scope.project}",
    )
    listing = scope.locations(
        "Cloud Run",
        f'get[separator="|"](metadata.namespace,metadata.name,{fields})',
        *platform,
        "gcloud",
        "run",
        kind,
        "list",
    )
    resources = []
    seen = set()
    region = "[a-z]+(-[a-z]+)+[0-9]+"
    pattern = (
        "[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?"
        if kind == "jobs"
        else "[a-z]([a-z0-9-]{0,47}[a-z0-9])?"
    )
    for row in listing:
        parts = row.split("|")
        if len(parts) not in (3, 4):
            stop(f"Unexpected Cloud Run resource in {kind}: {row}. Nothing deleted.")
        namespace, name, location = parts[:3]
        parent = parts[3] if len(parts) == 4 else ""
        if namespace not in (number, scope.project) or not re.fullmatch(pattern, name):
            stop(
                f"Unexpected Cloud Run resource in {kind} for {scope.project}: {namespace}/{name}. Nothing deleted."
            )
        if kind == "multi-region-services":
            if not re.fullmatch(f"{region}(,{region})*", location):
                stop(f"Invalid Cloud Run regions for {name}: {location}.")
            key = name
            multi_regions[name] = location.split(",")
        else:
            if (
                kind == "services"
                and name in multi_regions
                and (location == "global" or location in multi_regions[name])
            ):
                continue
            if not re.fullmatch(region, location):
                stop(f"Invalid Cloud Run region for {name}: {location}.")
            if parent:
                stop(
                    f"Could not verify the multi-region service for {location}/{name}. Nothing deleted."
                )
            key = f"{location}/{name}"
        if key in seen:
            stop(f"Duplicate Cloud Run resource in {kind}: {key}. Nothing deleted.")
        seen.add(key)
        resources.append((location, name))
    return resources


def cloudrun(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    multi_regions = {}
    multi = run_resources(
        scope,
        number,
        "multi-region-services",
        'metadata.annotations."run.googleapis.com/regions"',
        multi_regions,
    )
    services = run_resources(
        scope,
        number,
        "services",
        'region,metadata.labels."run.googleapis.com/multi-region-id"',
        multi_regions,
    )
    jobs = run_resources(scope, number, "jobs", "region", multi_regions)
    count = len(multi) + len(services)
    print(f"Cloud Run services: {count}")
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
    scope.batch(count + len(jobs), f"{count} Cloud Run services and {len(jobs)} jobs")
    for kind, resources in (
        ("multi-region-services", multi),
        ("services", services),
        ("jobs", jobs),
    ):
        for location, name in resources:
            flags = () if kind == "multi-region-services" else (f"--region={location}",)
            run(
                "env",
                "CLOUDSDK_RUN_PLATFORM=managed",
                f"CLOUDSDK_RUN_NAMESPACE={scope.project}",
                "gcloud",
                "run",
                kind,
                "delete",
                name,
                *flags,
                *scope.flags,
            )
