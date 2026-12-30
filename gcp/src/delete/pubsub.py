#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
from guard import Batch, gcloud


def list_resources(batch: Batch, kind: str) -> list[str]:
    names = gcloud(
        "pubsub", kind, "list", *batch.scope, "--format=get(name)"
    ).splitlines()
    for name in names:
        batch.validate(name, kind, r"[a-zA-Z][a-zA-Z0-9._~%+-]*")
    return names


batch = Batch.start()
subscriptions = list_resources(batch, "subscriptions")
topics = list_resources(batch, "topics")
for kind, names in (("subscriptions", subscriptions), ("topics", topics)):
    print(f"Pub/Sub {kind}: {len(names)}")
    for name in names:
        print(name)
print(
    "Deleting subscriptions discards their backlog. Deleting topics detaches remaining subscriptions, including those in other projects."
)
batch.confirm(
    len(subscriptions) + len(topics),
    f"{len(subscriptions)} Pub/Sub subscriptions and {len(topics)} topics",
)

for kind, names in (("subscriptions", subscriptions), ("topics", topics)):
    for name in names:
        gcloud(
            "pubsub",
            kind,
            "delete",
            name.rsplit("/", 1)[-1],
            *batch.scope,
            capture=False,
        )
