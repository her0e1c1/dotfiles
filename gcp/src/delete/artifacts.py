#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import re

from guard import Batch, die, gcloud

batch = Batch.start()
names = batch.list_all_locations(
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
        die(f"Invalid Artifact Registry location in {name}.")
    repository = batch.validate(
        name, f"locations/{location}/repositories", r"[a-z0-9][a-z0-9._-]*"
    )
    repositories.append((location, repository))

print(f"Artifact Registry repositories: {len(names)}")
for name in names:
    print(name)
print(
    "Deleting repositories removes their stored artifacts and breaks references to them."
)
batch.confirm(len(names), f"{len(names)} Artifact Registry repositories")

for location, repository in repositories:
    gcloud(
        "artifacts",
        "repositories",
        "delete",
        repository,
        f"--location={location}",
        *batch.scope,
        capture=False,
    )
