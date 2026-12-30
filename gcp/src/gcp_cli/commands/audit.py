from __future__ import annotations

import json
import re
import subprocess
import sys
import time
from collections import Counter
from typing import Annotated, Literal, TypedDict

import typer

from gcp_cli.runner import fail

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


Field = Literal["service", "resource", "location", "method"]
Group = dict[Field, str]


def read_entries(since: str, until: int, limit: int) -> Report:
    if sys.stderr.isatty():
        print(
            f"Reading Admin Activity for the last {since} (up to {limit} entries)...",
            file=sys.stderr,
        )
    command = [
        "./run.sh",
        "container/audit.py",
        f"--since={since}",
        f"--until={until}",
        f"--limit={limit}",
    ]
    response = subprocess.run(
        command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, check=True
    )
    report: Report = json.loads(response.stdout)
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


def pick[T](
    prompt: str, header: str, choices: list[tuple[T, str]], more: bool, keep_order: bool
) -> T | None:
    command = [
        "fzf",
        "--no-multi",
        "--wrap",
        r"--delimiter=\t",
        "--with-nth=2..",
        "--accept-nth=1",
        "--prompt",
        f"{prompt} > ",
        "--header",
        header,
    ]
    if more:
        command.extend(["--bind", "ctrl-l:become(echo more)"])
    if keep_order:
        command.append("--no-sort")
    rows = "".join(f"{index}\t{label}\n" for index, (_, label) in enumerate(choices))
    response = subprocess.run(
        command, input=rows.encode(), stdout=subprocess.PIPE, check=True
    )
    selected = response.stdout.strip()
    if selected == b"more":
        return None
    return choices[int(selected)][0]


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
    if not re.fullmatch(r"[1-9][0-9]*[mhd]", since):
        fail("Use --since with a positive duration such as 30m, 24h or 7d.")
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
