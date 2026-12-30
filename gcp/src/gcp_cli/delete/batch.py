import re

from .guard import Scope, gcloud


def artifacts(scope: Scope, number: str):
    repositories = gcloud(
        "artifacts",
        "repositories",
        "list",
        "--location=all",
        "--verbosity=warning",
        *scope.flags,
        "--format=get(name)",
        listing=True,
    ).splitlines()
    targets = []
    for name in repositories:
        parts = name.split("/")
        if len(parts) != 6 or not re.fullmatch("[a-z0-9]+(-[a-z0-9]+)*", parts[3]):
            raise SystemExit(f"Invalid Artifact Registry location in {name}.")
        location = parts[3]
        resource = scope.resource_id(number, name, f"locations/{location}/repositories")
        targets.append((resource, location))

    print(f"Artifact Registry repositories: {len(targets)}")
    for name in repositories:
        print(name)
    print("Deleting repositories removes their stored artifacts and breaks references to them.")
    if scope.confirm_batch(len(targets), f"{len(targets)} Artifact Registry repositories"):
        for resource, location in targets:
            gcloud(
                "artifacts",
                "repositories",
                "delete",
                resource,
                f"--location={location}",
                *scope.flags,
                stream=True,
            )


def pubsub(scope: Scope, number: str):
    targets = {}
    for kind in ("subscriptions", "topics"):
        names = gcloud(
            "pubsub", kind, "list", *scope.flags, "--format=get(name)", listing=True
        ).splitlines()
        targets[kind] = [scope.resource_id(number, name, kind) for name in names]
        print(f"Pub/Sub {kind}: {len(names)}")
        for name in names:
            print(name)
    print(
        "Deleting subscriptions discards their backlog. Deleting topics detaches remaining subscriptions, including those in other projects."
    )
    subscriptions, topics = len(targets["subscriptions"]), len(targets["topics"])
    if scope.confirm_batch(
        subscriptions + topics, f"{subscriptions} Pub/Sub subscriptions and {topics} topics"
    ):
        for kind, resources in targets.items():
            for resource in resources:
                gcloud("pubsub", kind, "delete", resource, *scope.flags, stream=True)


def secretmanager(scope: Scope, number: str):
    global_endpoint = "https://secretmanager.googleapis.com/"

    def secrets_at(location, action, *args, stream=False):
        options = () if location == "global" else (f"--location={location}",)
        endpoint = (
            f"https://secretmanager.{location}.rep.googleapis.com/" if options else global_endpoint
        )
        return gcloud(
            "secrets",
            action,
            *scope.flags,
            *options,
            *args,
            stream=stream,
            listing=action == "list",
            CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER=endpoint,
        )

    regions = gcloud(
        "secrets",
        "locations",
        "list",
        *scope.flags,
        "--format=get(locationId)",
        CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER=global_endpoint,
        listing=True,
    ).splitlines()
    if not regions:
        raise SystemExit("Could not determine Secret Manager locations.")
    locations = set(regions) | {"global", "us", "eu", "ca", "in"}
    locations.discard("europe-north1")
    secrets = []
    for location in sorted(locations):
        if not re.fullmatch("[a-z]+(-[a-z0-9]+)*", location):
            raise SystemExit(f"Invalid Secret Manager location: {location}.")
        collection = "secrets" if location == "global" else f"locations/{location}/secrets"
        for row in secrets_at(location, "list", "--format=get(name,etag)").splitlines():
            name, _, etag = row.partition("\t")
            resource = scope.resource_id(number, name, collection)
            if not etag or "\t" in etag:
                raise SystemExit(f"Could not verify the ETag for {name}.")
            secrets.append((location, name, resource, etag))

    print(f"Secret Manager secrets: {len(secrets)}")
    for _, name, _, _ in secrets:
        print(name)
    print("Deleting a secret permanently destroys all of its versions.")
    if scope.confirm_batch(
        len(secrets), f"{len(secrets)} Secret Manager secrets and all their versions"
    ):
        for location, _, resource, etag in secrets:
            secrets_at(location, "delete", f"--etag={etag}", "--", resource, stream=True)
