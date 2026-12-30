#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import re
import sys

from guard import Target, confirm_deletion, die, gcloud

if len(sys.argv) < 3:
    die("Expected a mode and a Cloud Storage URI.")
mode, uri, *args = sys.argv[1:]
target = Target.check(args)
if any(char in uri for char in "*?#["):
    die("Specify a literal URI without wildcards or a generation.")
if mode == "object":
    pattern = r"gs://[^/]+/.*[^/]"
    listing = ["objects", "describe", uri, "--format=value(storage_url)"]
    remove = ["rm", uri]
elif mode == "prefix":
    pattern = r"gs://[^/]+/[^/].*/"
    listing = ["ls", uri + "**"]
    remove = ["rm", uri + "**"]
elif mode == "bucket":
    pattern = r"gs://[^/]+/?"
    listing = ["ls", "--all-versions", "--recursive", uri]
    remove = ["rm", "--recursive", uri]
else:
    die(f"Unknown mode: {mode}")
if not re.fullmatch(pattern, uri):
    die(f"gcs-{mode} does not accept {uri}")

bucket = uri.removeprefix("gs://").partition("/")[0]
owner = gcloud(
    "storage",
    "buckets",
    "describe",
    f"gs://{bucket}",
    "--raw",
    "--format=value(projectNumber)",
)
number = gcloud("projects", "describe", target.project, "--format=value(projectNumber)")
if not re.fullmatch(r"[0-9]+", owner) or owner != number:
    die(f"The bucket of {uri} does not belong to project {target.project}.")

gcloud("storage", *listing, capture=False)
target.show(gcloud("config", "get-value", "account"))
target.require_execution()
print(
    "Deletion may be permanent and includes objects added after this listing. A failure stops the batch without rollback."
)
confirm_deletion(f"{mode} {uri}")
gcloud("storage", *remove, capture=False)
