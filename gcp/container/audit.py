#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
from datetime import UTC, datetime, timedelta, timezone
from typing import Any
from urllib.parse import quote

JST = timezone(timedelta(hours=9))


def display(value: str) -> str:
    return "".join(c if c.isprintable() else " " for c in value)


def principal(identity: dict[str, Any]) -> str:
    email = identity.get("firstPartyPrincipal", identity).get("principalEmail")
    return display(email or identity.get("principalSubject") or "Unknown")


def result(payload: dict[str, Any], operation: dict[str, bool]) -> str:
    code = payload.get("status", {}).get("code")
    if code:
        return f"ERROR ({code})"
    if operation.get("first") and not operation.get("last"):
        return "STARTED"
    return "OK"


def explorer_url(project: str, log_name: str, entry: dict[str, Any]) -> str:
    query = [f"logName={json.dumps(log_name)}"]
    query.extend(
        f"{field}={json.dumps(entry[field])}"
        for field in ("timestamp", "insertId")
        if entry.get(field)
    )
    if len(query) == 1:
        return ""
    encoded = quote("\n".join(query), safe="")
    return f"https://console.cloud.google.com/logs/query;query={encoded}?project={quote(project, safe='')}"


def location(name: str, labels: dict[str, str]) -> str:
    place = re.search(r"^projects/[^/]+/(?:locations|regions|zones)/([^/]+)", name)
    if place:
        return place[1]
    return labels.get("location") or labels.get("region") or labels.get("zone") or ""


def summary(
    project: str, log_name: str, entry: dict[str, Any]
) -> dict[str, str | list[str]]:
    payload = entry.get("protoPayload", {})
    auth = payload.get("authenticationInfo", {})
    delegates = auth.get("serviceAccountDelegationInfo", [])
    history = auth.get("serviceDelegationHistory", {})
    name = payload.get("resourceName") or "Unknown"
    labels = entry.get("resource", {}).get("labels", {})
    timestamp = entry.get("timestamp")
    time = "Unknown"
    if timestamp:
        time = (
            datetime.fromisoformat(timestamp)
            .astimezone(JST)
            .strftime("%Y-%m-%d %H:%M:%S")
        )
    return {
        "time": time,
        "service": display(payload.get("serviceName") or "Unknown"),
        "resource": display(name),
        "location": display(location(name, labels)),
        "method": display(payload.get("methodName") or "Unknown"),
        "actor": principal(auth),
        "delegatedBy": [principal(d) for d in delegates],
        "originalPrincipal": display(history.get("originalPrincipal") or ""),
        "result": result(payload, entry.get("operation", {})),
        "url": explorer_url(project, log_name, entry),
    }


def main() -> None:
    parser = argparse.ArgumentParser(prog="gcp audit", allow_abbrev=False)
    parser.add_argument("--since", required=True)
    parser.add_argument("--until", type=int, required=True)
    parser.add_argument("--limit", type=int, required=True)
    args = parser.parse_args()
    if not re.fullmatch(r"[1-9][0-9]*[mhd]", args.since):
        parser.error("--since takes a duration such as 30m, 24h or 7d")
    if args.limit < 1:
        parser.error("--limit must be positive")
    try:
        end = datetime.fromtimestamp(args.until, UTC)
        seconds = (
            int(args.since[:-1]) * {"m": 60, "h": 3600, "d": 86400}[args.since[-1]]
        )
        start = end - timedelta(seconds=seconds)
    except (OverflowError, ValueError, OSError):
        parser.error("time range is out of bounds")
    project = os.getenv("CLOUDSDK_CORE_PROJECT")
    if not project:
        parser.error("CLOUDSDK_CORE_PROJECT is required. Choose a target with gcp use.")
    log_name = f"projects/{project}/logs/cloudaudit.googleapis.com%2Factivity"
    query = (
        f'logName={json.dumps(log_name)} AND timestamp>="{start.isoformat()}" '
        f'AND timestamp<"{end.isoformat()}"'
    )
    command = [
        "gcloud",
        "logging",
        "read",
        query,
        f"--project={project}",
        "--order=desc",
        f"--limit={args.limit + 1}",
        (
            "--format=json(timestamp,insertId,operation.first,operation.last,"
            "resource.labels.location,resource.labels.region,resource.labels.zone,"
            "protoPayload.serviceName,protoPayload.resourceName,protoPayload.methodName,"
            "protoPayload.status.code,protoPayload.authenticationInfo.principalEmail,"
            "protoPayload.authenticationInfo.principalSubject,"
            "protoPayload.authenticationInfo.serviceAccountDelegationInfo,"
            "protoPayload.authenticationInfo.serviceDelegationHistory.originalPrincipal)"
        ),
        "--quiet",
    ]
    response = subprocess.run(command, stdout=subprocess.PIPE, check=False)
    if response.returncode:
        raise SystemExit(response.returncode)
    logs = json.loads(response.stdout)
    entries = [summary(project, log_name, entry) for entry in logs[: args.limit]]
    report = {"project": project, "more": len(logs) > args.limit, "entries": entries}
    print(json.dumps(report, separators=(",", ":")))


if __name__ == "__main__":
    main()
