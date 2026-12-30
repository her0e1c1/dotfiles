from __future__ import annotations

import json
import re
from datetime import UTC, datetime, timedelta, timezone
from typing import Any, TypedDict
from urllib.parse import quote

from gcp_cli.compose import active_project, json_output
from gcp_cli.runner import fail

JST = timezone(timedelta(hours=9))


class Entry(TypedDict):
    time: str
    service: str
    resource: str
    location: str
    method: str
    actor: str
    delegatedBy: list[str]
    originalPrincipal: str
    result: str
    url: str


class Report(TypedDict):
    project: str
    more: bool
    entries: list[Entry]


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


def summary(project: str, log_name: str, entry: dict[str, Any]) -> Entry:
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


def read_report(since: str, until: int, limit: int) -> Report:
    if not re.fullmatch(r"[1-9][0-9]*[mhd]", since):
        fail("--since takes a duration such as 30m, 24h or 7d")
    if limit < 1:
        fail("--limit must be positive")
    try:
        end = datetime.fromtimestamp(until, UTC)
        seconds = int(since[:-1]) * {"m": 60, "h": 3600, "d": 86400}[since[-1]]
        start = end - timedelta(seconds=seconds)
    except (OverflowError, ValueError, OSError):
        fail("time range is out of bounds")
    project = active_project()
    log_name = f"projects/{project}/logs/cloudaudit.googleapis.com%2Factivity"
    query = (
        f'logName={json.dumps(log_name)} AND timestamp>="{start.isoformat()}" '
        f'AND timestamp<"{end.isoformat()}"'
    )
    logs = json_output(
        "gcloud",
        "logging",
        "read",
        query,
        f"--project={project}",
        "--order=desc",
        f"--limit={limit + 1}",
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
    )
    entries = [summary(project, log_name, entry) for entry in logs[:limit]]
    return {"project": project, "more": len(logs) > limit, "entries": entries}
