#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import os
import re

from guard import Batch, die, gcloud

ENDPOINT = "CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER"


def secrets_at(batch: Batch, location: str, action: str, *args: str) -> str:
    command = ["secrets", action, *batch.scope]
    env = None
    if location != "global":
        command.append(f"--location={location}")
        env = {ENDPOINT: f"https://secretmanager.{location}.rep.googleapis.com/"}
    return gcloud(*command, *args, env=env, capture=action == "list")


batch = Batch.start()
os.environ[ENDPOINT] = "https://secretmanager.googleapis.com/"
regions = gcloud(
    "secrets", "locations", "list", *batch.scope, "--format=get(locationId)"
).splitlines()
if not regions:
    die("Could not determine Secret Manager locations.")
locations = sorted(set(regions) | {"global", "us", "eu", "ca", "in"})
secrets = []
for location in locations:
    if not re.fullmatch(r"[a-z]+(-[a-z0-9]+)*", location):
        die(f"Invalid Secret Manager location: {location}.")
    if location == "europe-north1":
        continue
    collection = "secrets" if location == "global" else f"locations/{location}/secrets"
    for row in secrets_at(
        batch, location, "list", "--format=get(name,etag)"
    ).splitlines():
        name, _, etag = row.partition("\t")
        secret_id = batch.validate(name, collection, r"[a-zA-Z0-9_-]+")
        if not etag or "\t" in etag:
            die(f"Could not verify the ETag for {name}.")
        secrets.append((name, location, secret_id, etag))

print(f"Secret Manager secrets: {len(secrets)}")
for name, _, _, _ in secrets:
    print(name)
print("Deleting a secret permanently destroys all of its versions.")
batch.confirm(
    len(secrets), f"{len(secrets)} Secret Manager secrets and all their versions"
)

for _, location, secret_id, etag in secrets:
    secrets_at(batch, location, "delete", f"--etag={etag}", "--", secret_id)
