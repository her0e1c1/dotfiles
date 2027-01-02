import json
import re
import sys
import time
from collections import Counter
from datetime import datetime
from typing import Annotated, Any, Literal, TypedDict

import typer

from gcp_cli.compose import active_project, gcloud
from gcp_cli.fzf import pick
from gcp_cli.log_query import JST, explorer_url, time_filter
from gcp_cli.table import printable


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


def principal(identity: dict[str, Any]) -> str:
    email = identity.get("firstPartyPrincipal", identity).get("principalEmail")
    return printable(email or identity.get("principalSubject") or "Unknown")


def result(payload: dict[str, Any], operation: dict[str, bool]) -> str:
    code = payload.get("status", {}).get("code")
    if code:
        return f"ERROR ({code})"
    if operation.get("first") and not operation.get("last"):
        return "STARTED"
    return "OK"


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
        "service": printable(payload.get("serviceName") or "Unknown"),
        "resource": printable(name),
        "location": printable(location(name, labels)),
        "method": printable(payload.get("methodName") or "Unknown"),
        "actor": principal(auth),
        "delegatedBy": [principal(d) for d in delegates],
        "originalPrincipal": printable(history.get("originalPrincipal") or ""),
        "result": result(payload, entry.get("operation", {})),
        "url": explorer_url(project, log_name, entry),
    }


def read_report(since: str, until: int, limit: int) -> Report:
    window = time_filter(since, until)
    project = active_project()
    log_name = f"projects/{project}/logs/cloudaudit.googleapis.com%2Factivity"
    query = f"logName={json.dumps(log_name)} AND {window}"
    logs = gcloud.json(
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


SERVICES = {
    "run": "Cloud Run",
    "compute": "Compute Engine",
    "container": "GKE",
    "cloudsql": "Cloud SQL",
    "storage": "Cloud Storage",
    "bigquery": "BigQuery",
    "pubsub": "Pub/Sub",
    "secretmanager": "Secret Manager",
    "iam": "IAM",
    "cloudresourcemanager": "Resource Manager",
}


Field = Literal["service", "resource", "location", "method"]


Group = dict[Field, str]


def read_entries(since: str, until: int, limit: int) -> Report:
    if sys.stderr.isatty():
        print(
            f"Reading Admin Activity for the last {since} (up to {limit} entries)...",
            file=sys.stderr,
        )
    report = read_report(since, until, limit)
    if not report["entries"]:
        print(
            f"No Admin Activity logs found in {report['project']} in the last {since}. Try a longer --since."
        )
        raise SystemExit(0)
    return report


def title(group: Group) -> str:
    if "service" in group:
        service = group["service"]
        name = SERVICES.get(service.removesuffix(".googleapis.com"))
        return f"{name}  {service}" if name else service
    if "resource" in group:
        resource = group["resource"]
        short = resource.rsplit("/", 1)[-1] if "/" in resource else ""
        return "  ".join(filter(None, (short, group["location"], resource)))
    return group["method"]


def groups(
    entries: list[Entry], fields: tuple[Field, ...], plural: str
) -> list[tuple[Group, str]]:
    counts = Counter(tuple(entry[field] for field in fields) for entry in entries)
    choices: list[tuple[Group, str]] = [({}, f"All {plural} ({len(entries)})")]
    for key, count in counts.items():
        group = dict(zip(fields, key, strict=True))
        choices.append((group, f"{title(group)} ({count})"))
    return choices


def history(entry: Entry, filters: Group) -> str:
    parts = [
        entry["time"],
        entry["actor"],
        entry["method"].rsplit(".", 1)[-1],
        entry["result"],
    ]
    if "service" not in filters:
        parts.append(entry["service"])
    if "resource" not in filters:
        parts.extend([entry["resource"], entry["location"]])
    parts.extend(f"via {actor}" for actor in entry["delegatedBy"])
    if entry["originalPrincipal"]:
        parts.append(f"initiated by {entry['originalPrincipal']}")
    return "  ".join(filter(None, parts))


def picker_header(report: Report, since: str, limit: int, filters: Group) -> str:
    header = f"{report['project']}  •  Last {since}"
    if report["more"]:
        header += f"  •  Latest {limit} entries only  •  Ctrl-L: load more"
    parts = [filters.get(k) for k in ("service", "location", "resource", "method")]
    context = "  /  ".join(filter(None, parts))
    return f"{header}\n{context}" if context else header


def show(project: str, entry: Entry) -> None:
    print(f"Project       {project}")
    print(f"Time          {entry['time']} JST")
    print(f"Service       {entry['service']}")
    print(f"Operation     {entry['method']}")
    print(f"Resource      {entry['resource']}")
    if entry["location"]:
        print(f"Location      {entry['location']}")
    print(f"Actor         {entry['actor']}")
    for actor in entry["delegatedBy"]:
        print(f"Delegated by  {actor}")
    if entry["originalPrincipal"]:
        print(f"Initiated by  {entry['originalPrincipal']}")
    print(f"Result        {entry['result']}")
    if entry["url"]:
        print(f"\nLogs Explorer\n{entry['url']}")


def audit(
    since: Annotated[
        str, typer.Option(help="Duration such as 30m, 24h or 7d.")
    ] = "24h",
) -> None:
    """Search Admin Activity and inspect one change in JST.

    Choose a service, resource, operation and entry with fzf. Enter shows details
    and a Logs Explorer link. Ctrl-L loads more than the latest 1,000 entries.
    Esc cancels.
    """
    until = int(time.time())
    limit = 1000
    report = read_entries(since, until, limit)
    filters: Group = {}
    steps: list[tuple[str, tuple[Field, ...], str]] = [
        ("Service", ("service",), "services"),
        ("Resource", ("resource", "location"), "resources"),
        ("Operation", ("method",), "operations"),
        ("Entry (JST)", (), ""),
    ]
    for prompt, fields, plural in steps:
        while True:
            entries = [
                entry
                for entry in report["entries"]
                if all(entry[k] == v for k, v in filters.items())
            ]
            header = picker_header(report, since, limit, filters)
            if fields:
                choices = groups(entries, fields, plural)
                group = pick(prompt, header, choices, report["more"], keep_order=False)
                if group is not None:
                    filters.update(group)
                    break
            else:
                events = [(entry, history(entry, filters)) for entry in entries]
                selected = pick(prompt, header, events, report["more"], keep_order=True)
                if selected is not None:
                    show(report["project"], selected)
                    return
            limit *= 2
            report = read_entries(since, until, limit)
