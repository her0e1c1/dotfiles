import json
import re
import subprocess
import sys
import time
from collections import Counter
from datetime import UTC, datetime, timedelta, timezone
from typing import Annotated
from urllib.parse import quote

import typer

from .config import current_project
from .display import display
from .runner import fail, invoke, run

JST = timezone(timedelta(hours=9))


def principal(identity):
    email = identity.get("firstPartyPrincipal", identity).get("principalEmail")
    return display(email or identity.get("principalSubject") or "Unknown")


def result(payload, operation):
    code = payload.get("status", {}).get("code")
    if code:
        return f"ERROR ({code})"
    if operation.get("first") and not operation.get("last"):
        return "STARTED"
    return "OK"


def explorer_url(project, log_name, entry):
    query = [f"logName={json.dumps(log_name)}"]
    for field in ("timestamp", "insertId"):
        if entry.get(field):
            query.append(f"{field}={json.dumps(entry[field])}")
    if len(query) == 1:
        return ""
    encoded = quote("\n".join(query), safe="")
    return f"https://console.cloud.google.com/logs/query;query={encoded}?project={quote(project, safe='')}"


def location(name, labels):
    place = re.search(r"^projects/[^/]+/(?:locations|regions|zones)/([^/]+)", name)
    if place:
        return place[1]
    return labels.get("location") or labels.get("region") or labels.get("zone") or ""


def summary(project, log_name, entry):
    payload = entry.get("protoPayload", {})
    auth = payload.get("authenticationInfo", {})
    delegates = auth.get("serviceAccountDelegationInfo", [])
    history = auth.get("serviceDelegationHistory", {})
    name = payload.get("resourceName") or "Unknown"
    labels = entry.get("resource", {}).get("labels", {})
    timestamp = entry.get("timestamp")
    time = "Unknown"
    if timestamp:
        time = datetime.fromisoformat(timestamp).astimezone(JST).strftime("%Y-%m-%d %H:%M:%S")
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


def read(project, since, until, limit):
    if not re.fullmatch(r"[1-9][0-9]*[mhd]", since):
        fail("--since takes a duration such as 30m, 24h or 7d")
    try:
        end = datetime.fromtimestamp(until, UTC)
        seconds = int(since[:-1]) * {"m": 60, "h": 3600, "d": 86400}[since[-1]]
        start = end - timedelta(seconds=seconds)
    except (OverflowError, ValueError, OSError):
        fail("time range is out of bounds")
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
    ]
    logs = json.loads(run(*command, capture=True, stdin=subprocess.DEVNULL).stdout)
    return [summary(project, log_name, log) for log in logs[:limit]], len(logs) > limit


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


def history(entry, filters):
    parts = [entry["time"], entry["actor"], entry["method"].split(".")[-1], entry["result"]]
    if "service" not in filters:
        parts.append(entry["service"])
    if "resource" not in filters:
        parts.extend([entry["resource"], entry["location"]])
    parts.extend(f"via {who}" for who in entry["delegatedBy"])
    if who := entry["originalPrincipal"]:
        parts.append(f"initiated by {who}")
    return "  ".join(filter(None, parts))


def choices(entries, step, filters):
    matching = [item for item in entries if all(item[k] == v for k, v in filters.items())]
    if step == "entry":
        return [(history(item, filters), item) for item in matching]
    plural = {"service": "services", "resource": "resources", "method": "operations"}[step]
    rows = [(f"All {plural} ({len(matching)})", filters)]
    keys = ("resource", "location") if step == "resource" else (step,)
    counts = Counter(tuple(item[key] for key in keys) for item in matching)
    for key, count in counts.items():
        value = key[0]
        title = value
        if step == "service":
            name = SERVICES.get(value.removesuffix(".googleapis.com"))
            if name:
                title = f"{name}  {value}"
        elif step == "resource":
            short = value.split("/")[-1] if "/" in value else ""
            title = "  ".join(filter(None, (short, key[1], value)))
        rows.append((f"{title} ({count})", filters | dict(zip(keys, key, strict=True))))
    return rows


def select(rows, prompt, header, more, last):
    options = [
        "fzf",
        "--no-multi",
        "--wrap",
        "--delimiter=\t",
        "--with-nth=2..",
        "--accept-nth=1",
        "--prompt",
        f"{prompt} > ",
        "--header",
        header,
    ]
    if more:
        options.extend(["--bind", "ctrl-l:become(echo more)"])
    if last:
        options.append("--no-sort")
    labels = "".join(f"{i}\t{label}\n" for i, (label, _) in enumerate(rows))
    choice = invoke(*options, input=labels, capture=True).stdout.strip()
    if choice == "more" and more:
        return None
    if not choice.isdecimal() or int(choice) >= len(rows):
        fail("No matching entry.", 1)
    return rows[int(choice)][1]


def details(project, entry):
    print(f"Project       {project}")
    print(f"Time          {entry['time']} JST")
    print(f"Service       {entry['service']}")
    print(f"Operation     {entry['method']}")
    print(f"Resource      {entry['resource']}")
    if location := entry["location"]:
        print(f"Location      {location}")
    print(f"Actor         {entry['actor']}")
    for who in entry["delegatedBy"]:
        print(f"Delegated by  {who}")
    if who := entry["originalPrincipal"]:
        print(f"Initiated by  {who}")
    print(f"Result        {entry['result']}")
    if url := entry["url"]:
        print(f"\nLogs Explorer\n{url}")


def audit(
    since: Annotated[
        str, typer.Option(help="Look back a positive number of minutes, hours or days.")
    ] = "24h",
):
    """Trace changes in Admin Activity. Ctrl-L loads older events, Esc cancels. Times are in JST."""
    project = current_project()
    until = int(time.time())
    filters = {}
    limit = 1000

    def load():
        if sys.stderr.isatty():
            typer.echo(
                f"Reading Admin Activity for the last {since} (up to {limit} entries)...", err=True
            )
        entries, more = read(project, since, until, limit)
        if not entries:
            typer.echo(
                f"No Admin Activity logs found in {project} in the last {since}. Try a longer --since."
            )
            raise typer.Exit()
        return entries, more

    entries, more = load()
    for step, prompt in (
        ("service", "Service"),
        ("resource", "Resource"),
        ("method", "Operation"),
        ("entry", "Entry (JST)"),
    ):
        while True:
            header = f"{project}  •  Last {since}"
            if more:
                header += f"  •  Latest {limit} entries only  •  Ctrl-L: load more"
            if filters:
                header += "\n" + "  /  ".join(
                    filters[k]
                    for k in ("service", "location", "resource", "method")
                    if filters.get(k)
                )
            picked = select(choices(entries, step, filters), prompt, header, more, step == "entry")
            if picked is not None:
                break
            limit *= 2
            entries, more = load()
        if step == "entry":
            details(project, picked)
        else:
            filters = picked
