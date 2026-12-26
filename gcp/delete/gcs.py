"""Preview and conditionally delete Cloud Storage objects or a whole bucket."""

import argparse
import http.client
import json
import os
import re
import subprocess
import sys
from urllib.parse import quote, urlencode


def gcloud(*args):
    return subprocess.check_output(["gcloud", *args], stdin=subprocess.DEVNULL, text=True).strip()


def credentials(project):
    # Require the identity shown in the preview to be the one issuing the requests.
    fields = (
        "core.account,auth.impersonate_service_account,"
        "auth.access_token_file,auth.credential_file_override"
    )
    config = json.loads(gcloud("config", "list", f"--format=json({fields})")) or {}
    account = config.get("core", {}).get("account")
    if not account or config.get("auth"):
        sys.exit("Use a signed-in gcloud account without impersonation or credential overrides.")
    number = gcloud(
        "projects",
        "describe",
        project,
        f"--account={account}",
        "--format=value(projectNumber)",
    )
    if not re.fullmatch(r"[1-9][0-9]*", number):
        sys.exit("Could not verify the target project number.")
    token = gcloud("auth", "print-access-token", f"--account={account}")
    if not token:
        sys.exit("No access token for the selected account.")
    return account, number, token


def parse_uri(mode, uri):
    match = re.fullmatch(r"gs://([a-z0-9][a-z0-9._-]+[a-z0-9])(?:/(.*))?", uri)
    if mode == "bucket":
        if not match or match[2]:
            sys.exit("Specify one literal gs://bucket or gs://bucket/ without a path.")
        return match[1], ""
    if not match or not match[2] or not uri.isprintable() or any(c in uri for c in "*?[]#"):
        sys.exit("Specify one literal gs://bucket/path without wildcards or a generation.")
    bucket, path = match.groups()
    if (mode == "prefix") != path.endswith("/"):
        sys.exit("Use a trailing slash for a prefix and omit it for a single object.")
    if any(part in ("", ".", "..") for part in path.removesuffix("/").split("/")):
        sys.exit("The path must be nonempty and have no empty, '.' or '..' segments.")
    return bucket, path


class Bucket:
    # A recreated bucket can have the same name and metageneration.
    IDENTITY_FIELDS = "projectNumber,timeCreated,metageneration"

    def __init__(self, name, token):
        self.connection = http.client.HTTPSConnection("storage.googleapis.com", timeout=30)
        self.base = f"/storage/v1/b/{name}"
        self.headers = {"Authorization": f"Bearer {token}"}

    def request(self, method, path, **params):
        # Use the JSON API so every object name is literal, even when it contains a glob.
        url = self.base + path + "?" + urlencode(params)
        self.connection.request(method, url, headers=self.headers)
        response = self.connection.getresponse()
        body = response.read()
        if response.status == 412:
            sys.exit(
                f"Precondition failed (HTTP 412) at {path or 'bucket'}. Review a fresh preview."
            )
        if response.status == 409 and method == "DELETE" and not path:
            sys.exit(
                "Bucket deletion failed (HTTP 409). Check for remaining objects and preview again."
            )
        if response.status != (204 if method == "DELETE" else 200):
            sys.exit(f"{method} {path or 'bucket'} failed (HTTP {response.status}).")
        if method == "GET":
            return json.loads(body)

    def check_unchanged(self, expected):
        if self.request("GET", "", fields=self.IDENTITY_FIELDS) != expected:
            sys.exit("Bucket changed since preview. Stopped. Review a fresh preview.")

    def objects(self, mode, path):
        if mode == "object":
            yield self.request("GET", "/o/" + quote(path, safe=""), fields="name,generation")
            return

        params = {"versions": "true"} if mode == "bucket" else {"prefix": path}
        params["fields"] = "nextPageToken,items(name,generation)"
        while True:
            page = self.request("GET", "/o", **params)
            yield from page.get("items", [])
            if not page.get("nextPageToken"):
                return
            params["pageToken"] = page["nextPageToken"]

    def delete_object(self, mode, name, generation):
        path = "/o/" + quote(name, safe="")
        # Only bucket deletion selects archived versions. The other modes must
        # fail if the live generation has changed since the preview.
        if mode == "bucket":
            self.request("DELETE", path, generation=generation)
        else:
            self.request("DELETE", path, ifGenerationMatch=generation)


def main():
    parser = argparse.ArgumentParser(allow_abbrev=False)
    parser.add_argument("mode", choices=["object", "prefix", "bucket"])
    parser.add_argument("target")
    parser.add_argument("uri")
    parser.add_argument("--execute", action="store_true")
    args = parser.parse_args()

    if args.execute and not (sys.stdin.isatty() and sys.stdout.isatty()):
        sys.exit("--execute requires an interactive terminal.")
    environment = os.environ.get("ENVIRONMENT")
    if environment not in ("dev", "stg", "staging"):
        sys.exit("The target file must set ENVIRONMENT to dev, stg or staging.")
    project = os.environ.get("CLOUDSDK_CORE_PROJECT", "")
    if not re.fullmatch(r"[a-z][a-z0-9-]{4,28}[a-z0-9]", project) or os.environ.get(
        "CLOUDSDK_ACTIVE_CONFIG_NAME"
    ):
        sys.exit("Use a target with a valid project ID and no gcloud configuration override.")

    bucket, path = parse_uri(args.mode, args.uri)
    account, number, token = credentials(project)
    storage = Bucket(bucket, token)
    whole_bucket = args.mode == "bucket"
    fields = Bucket.IDENTITY_FIELDS if whole_bucket else "projectNumber"
    metadata = storage.request("GET", "", fields=fields)
    if metadata.get("projectNumber") != number:
        sys.exit(f"Bucket gs://{bucket} does not belong to project {project}.")
    if whole_bucket and (
        not metadata.get("timeCreated")
        or not re.fullmatch(r"[1-9][0-9]*", metadata.get("metageneration", ""))
    ):
        sys.exit("Could not verify the bucket creation time and metageneration.")

    # Finish reading every page before confirmation. Never list again after approval.
    plan = []
    for item in storage.objects(args.mode, path):
        name, generation = item["name"], item["generation"]
        matches = name == path if args.mode == "object" else name.startswith(path)
        if not name or not matches or not re.fullmatch(r"[1-9][0-9]*", generation):
            sys.exit("Unexpected object or generation in the response. Nothing deleted.")
        plan.append((name, generation))

    # The server can close an idle connection while the user reviews a long list.
    storage.connection.close()
    for name, generation in plan:
        uri = f"gs://{bucket}/{name}"
        print(f"  {uri!r}  generation {generation}")
    print(f"Target: {args.target} ({environment})   Project: {project}   Account: {account}")
    if whole_bucket:
        print(f"Bucket: {args.uri}   Object versions: {len(plan)}")
        print(
            "Deletion order: all listed versions, including older versions, then the bucket itself."
        )
    else:
        print(f"{args.mode.capitalize()}: {args.uri}   Live objects: {len(plan)}")
        if not plan:
            print("Nothing deleted.")
            return
    if not args.execute:
        print("Dry run. Nothing deleted.")
        return
    print("Deletion may be permanent. A failure stops the batch without rollback.")
    if input("Type the project ID: ") != project or input("Type the full gs:// URI: ") != args.uri:
        sys.exit("Confirmation did not match. Nothing deleted.")

    if whole_bucket and plan:
        storage.check_unchanged(metadata)
    for name, generation in plan:
        storage.delete_object(args.mode, name, generation)
        print(f"Deleted {name!r} (generation {generation})", flush=True)
    if whole_bucket:
        storage.check_unchanged(metadata)
        storage.request("DELETE", "", ifMetagenerationMatch=metadata["metageneration"])
        print(f"Deleted bucket gs://{bucket}")


if __name__ == "__main__":
    try:
        main()
    except (EOFError, KeyboardInterrupt):
        sys.exit("Stopped.")
    except (
        OSError,
        http.client.HTTPException,
        subprocess.CalledProcessError,
        ValueError,
        KeyError,
        TypeError,
    ) as error:
        sys.exit(f"Stopped: {error}")
