import re
from collections.abc import Iterator

from gcp_cli.commands.delete.guard import Scope, stop
from gcp_cli.compose import gcloud

RUN_REGION = "[a-z]+(-[a-z]+)+[0-9]+"


def artifacts(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    names = scope.locations(
        "Artifact Registry",
        "get(name)",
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
        gcloud.run(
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
        names = gcloud.output(
            "pubsub", kind, "list", *scope.flags, "--format=get(name)"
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
            gcloud.run("pubsub", kind, "delete", identifier, *scope.flags)


def secret_options(scope: Scope, location: str) -> tuple[tuple[str, ...], str]:
    endpoint = "https://secretmanager.googleapis.com/"
    flags = scope.flags
    if location != "global":
        endpoint = f"https://secretmanager.{location}.rep.googleapis.com/"
        flags += (f"--location={location}",)
    return flags, f"CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER={endpoint}"


def secretmanager(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    flags, endpoint = secret_options(scope, "global")
    regions = gcloud.output(
        "secrets",
        "locations",
        "list",
        *flags,
        "--format=get(locationId)",
        env=(endpoint,),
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
        flags, endpoint = secret_options(scope, location)
        listing = gcloud.output(
            "secrets", "list", *flags, "--format=get(name,etag)", env=(endpoint,)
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
        flags, endpoint = secret_options(scope, location)
        gcloud.run(
            "secrets",
            "delete",
            *flags,
            f"--etag={etag}",
            "--",
            identifier,
            env=(endpoint,),
        )


def run_env(scope: Scope) -> tuple[str, ...]:
    return (
        "CLOUDSDK_RUN_PLATFORM=managed",
        f"CLOUDSDK_RUN_NAMESPACE={scope.project}",
    )


def run_rows(
    scope: Scope, number: str, kind: str, fields: str
) -> Iterator[tuple[str, str, str]]:
    listing = scope.locations(
        "Cloud Run",
        f'get[separator="|"](metadata.namespace,metadata.name,{fields})',
        "run",
        kind,
        "list",
        env=run_env(scope),
    )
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
        if namespace not in (number, scope.project) or not re.fullmatch(pattern, name):
            stop(
                f"Unexpected Cloud Run resource in {kind} for {scope.project}: {namespace}/{name}. Nothing deleted."
            )
        yield name, location, parts[3] if len(parts) == 4 else ""


def multi_region_services(scope: Scope, number: str) -> dict[str, str]:
    kind = "multi-region-services"
    services: dict[str, str] = {}
    for name, regions, _ in run_rows(
        scope, number, kind, 'metadata.annotations."run.googleapis.com/regions"'
    ):
        if not re.fullmatch(f"{RUN_REGION}(,{RUN_REGION})*", regions):
            stop(f"Invalid Cloud Run regions for {name}: {regions}.")
        if name in services:
            stop(f"Duplicate Cloud Run resource in {kind}: {name}. Nothing deleted.")
        services[name] = regions
    return services


def regional_resources(
    scope: Scope,
    number: str,
    kind: str,
    fields: str,
    covered: frozenset[tuple[str, str]] = frozenset(),
) -> list[tuple[str, str]]:
    resources: list[tuple[str, str]] = []
    for name, region, parent in run_rows(scope, number, kind, fields):
        if (region, name) in covered:
            continue
        if not re.fullmatch(RUN_REGION, region):
            stop(f"Invalid Cloud Run region for {name}: {region}.")
        if parent:
            stop(
                f"Could not verify the multi-region service for {region}/{name}. Nothing deleted."
            )
        if (region, name) in resources:
            stop(
                f"Duplicate Cloud Run resource in {kind}: {region}/{name}. Nothing deleted."
            )
        resources.append((region, name))
    return resources


def delete_run(scope: Scope, kind: str, name: str, *flags: str) -> None:
    gcloud.run("run", kind, "delete", name, *flags, *scope.flags, env=run_env(scope))


def cloudrun(scope: Scope) -> None:
    number = scope.project_number()
    scope.describe()
    multi = multi_region_services(scope, number)
    covered = frozenset(
        (region, name)
        for name, regions in multi.items()
        for region in ("global", *regions.split(","))
    )
    services = regional_resources(
        scope,
        number,
        "services",
        'region,metadata.labels."run.googleapis.com/multi-region-id"',
        covered,
    )
    jobs = regional_resources(scope, number, "jobs", "region")
    count = len(multi) + len(services)
    print(f"Cloud Run services: {count}")
    for name, regions in multi.items():
        print(f"{regions}/{name} (multi-region)")
    for location, name in services:
        print(f"{location}/{name}")
    print(f"Cloud Run jobs: {len(jobs)}")
    for location, name in jobs:
        print(f"{location}/{name}")
    print(
        "Deleting services removes all revisions. Deleting jobs stops all running executions."
    )
    scope.batch(count + len(jobs), f"{count} Cloud Run services and {len(jobs)} jobs")
    for name in multi:
        delete_run(scope, "multi-region-services", name)
    for kind, resources in (("services", services), ("jobs", jobs)):
        for region, name in resources:
            delete_run(scope, kind, name, f"--region={region}")
