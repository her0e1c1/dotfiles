import re

from .guard import Scope, gcloud


def storage(mode, uri, execute):
    if any(c in uri for c in "*?#["):
        raise SystemExit("Specify a literal URI without wildcards or a generation.")
    patterns = {
        "object": r"gs://[^/]+/.*[^/]",
        "prefix": r"gs://[^/]+/[^/].*/",
        "bucket": r"gs://[^/]+/?",
    }
    if not uri.isprintable() or not re.fullmatch(patterns[mode], uri):
        raise SystemExit(f"gcs-{mode} does not accept {uri}")
    scope = Scope.load(execute)
    bucket = uri.split("/")[2]
    owner = gcloud(
        "storage",
        "buckets",
        "describe",
        f"gs://{bucket}",
        "--raw",
        "--format=value(projectNumber)",
        *scope.flags,
    )
    if owner != scope.project_number():
        raise SystemExit(f"The bucket of {uri} does not belong to project {scope.project}.")
    match mode:
        case "object":
            listing = ("objects", "describe", uri, "--format=value(storage_url)")
            removal = ("rm", uri)
        case "prefix":
            listing = ("ls", uri + "**")
            removal = ("rm", uri + "**")
        case "bucket":
            listing = ("ls", "--all-versions", "--recursive", uri)
            removal = ("rm", "--recursive", uri)
    gcloud("storage", *listing, *scope.flags, stream=True, listing=True)
    scope.describe()
    if scope.preview():
        return
    print(
        "Deletion may be permanent and includes objects added after this listing. A failure stops the batch without rollback."
    )
    scope.confirm(f"{mode} {uri}")
    gcloud("storage", *removal, *scope.flags, stream=True)
