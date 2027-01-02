import codecs
import json
import os
import sys
import time
from collections import Counter
from collections.abc import Iterable, Iterator
from dataclasses import dataclass
from datetime import datetime
from typing import Annotated, Any

import typer

from gcp_cli.compose import active_project, gcloud
from gcp_cli.fzf import pick
from gcp_cli.log_query import JST, explorer_url, time_filter
from gcp_cli.runner import fail
from gcp_cli.streaming import cloud_process, interrupted
from gcp_cli.table import printable

type Entry = dict[str, Any]

RESOURCES = {
    "cloud_run_revision": ("Cloud Run", "service_name"),
    "cloud_run_job": ("Cloud Run", "job_name"),
    "k8s_container": ("GKE", "container_name"),
    "k8s_pod": ("GKE", "pod_name"),
    "k8s_node": ("GKE", "node_name"),
    "cloudsql_database": ("Cloud SQL", "database_id"),
    "build": ("Cloud Build", "build_id"),
    "gce_instance": ("Compute Engine", "instance_id"),
}
LEVELS = [
    "DEFAULT",
    "DEBUG",
    "INFO",
    "NOTICE",
    "WARNING",
    "ERROR",
    "CRITICAL",
    "ALERT",
    "EMERGENCY",
]


def source(entry: Entry) -> tuple[str, str]:
    resource = entry.get("resource", {})
    kind = resource.get("type", "Unknown")
    service, key = RESOURCES.get(kind, (kind, ""))
    labels = resource.get("labels", {})
    name = (
        labels.get(key)
        or entry.get("logName", entry.get("log_name", "")).split("/")[-1]
    )
    return printable(service), printable(name or "-")


def message(entry: Entry) -> str:
    payload = entry.get("jsonPayload") or entry.get("json_payload") or {}
    request = entry.get("httpRequest") or entry.get("http_request") or {}
    proto = entry.get("protoPayload") or entry.get("proto_payload") or {}
    text = (
        entry.get("textPayload")
        or entry.get("text_payload")
        or payload.get("message")
        or proto.get("methodName")
        or proto.get("method_name")
    )
    if not text and request:
        text = " ".join(
            str(request.get(key, ""))
            for key in (
                "requestMethod",
                "requestUrl",
                "request_method",
                "request_url",
                "status",
            )
            if key in request
        )
    return printable(str(text or json.dumps(payload or proto, ensure_ascii=False)))


def local_time(entry: Entry) -> str:
    timestamp = entry.get("timestamp")
    return (
        datetime.fromisoformat(timestamp).astimezone(JST).strftime("%Y-%m-%d %H:%M:%S")
        if timestamp
        else "-"
    )


def line(entry: Entry, color: bool) -> str:
    level = entry.get("severity", "DEFAULT")
    if isinstance(level, int):
        level = LEVELS[level // 100] if 0 <= level <= 800 else str(level)
    level = printable(level)
    if color:
        code = 31 if level in LEVELS[5:] else 33 if level == "WARNING" else 36
        level = f"\033[{code}m{level}\033[0m"
    return "  ".join((local_time(entry), level, *source(entry), message(entry)))


def browse(project: str, entries: list[Entry], header: str) -> None:
    for index, field in enumerate(("Service", "Resource")):
        counts = Counter(source(entry)[index] for entry in entries)
        choices = [
            ("", f"All ({len(entries)})"),
            *((name, f"{name} ({n})") for name, n in counts.most_common()),
        ]
        chosen = pick(field, header, choices, False, False)
        if chosen:
            entries = [entry for entry in entries if source(entry)[index] == chosen]
            header += f" / {chosen}"
    browse_entries(project, entries, header)


def browse_entries(project: str, entries: list[Entry], header: str) -> None:
    selected = pick(
        "Entry (JST)",
        header,
        [(entry, line(entry, True)) for entry in entries],
        False,
        True,
        ansi=True,
    )
    if selected:
        print(json.dumps(selected, indent=2, ensure_ascii=False))
        if url := explorer_url(project, selected["logName"], selected):
            print(f"\nLogs Explorer\n{url}")


def stream_entries(chunks: Iterable[bytes]) -> Iterator[Entry]:
    decoder = json.JSONDecoder()
    pending = ""
    for chunk in codecs.iterdecode(chunks, "utf-8"):
        pending += chunk
        while pending := pending.lstrip(" \r\n\t[,"):
            if pending.startswith("]"):
                return
            try:
                entry, end = decoder.raw_decode(pending)
            except json.JSONDecodeError:
                break
            yield entry
            pending = pending[end:]
    if pending:
        json.loads(pending)


def follow_logs(args: list[str]) -> None:
    command = gcloud.command(
        "beta", "logging", "tail", *args, env=["PYTHONUNBUFFERED=1"]
    )
    with interrupted(), cloud_process(*command, capture=True) as process:
        assert process.stdout is not None
        fd = process.stdout.fileno()
        for entry in stream_entries(iter(lambda: os.read(fd, 65536), b"")):
            print(line(entry, sys.stdout.isatty()), flush=True)


def log_args(project: str, query: str) -> list[str]:
    return [query, f"--project={project}", "--format=json", "--quiet"]


def history(project: str, query: str, limit: int) -> list[Entry]:
    return gcloud.json(
        "logging", "read", *log_args(project, query), "--order=desc", f"--limit={limit}"
    )


def logs(  # noqa: PLR0913, PLR0917
    text: Annotated[
        str | None, typer.Argument(help="Literal text to match across log fields.")
    ] = None,
    since: Annotated[
        str | None,
        typer.Option(help="History window such as 30m, 1h or 7d (default 1h)."),
    ] = None,
    error: Annotated[
        bool, typer.Option("--error", help="Show ERROR and higher severities.")
    ] = False,
    follow: Annotated[
        bool, typer.Option("--follow", "-f", help="Stream new entries until Ctrl-C.")
    ] = False,
    run: Annotated[str | None, typer.Option(help="Cloud Run service name.")] = None,
    gke: Annotated[str | None, typer.Option(help="GKE container name.")] = None,
    trace: Annotated[
        str | None,
        typer.Option(
            help="Trace ID to follow one request's entries across services in the target project."
        ),
    ] = None,
) -> None:
    """Search the target project's logs or follow new entries in JST.

    Browse the latest 1,000 matches by service and resource with fzf.
    Enter shows the full entry and Logs Explorer link. Pipe to print rows.
    Follow uses Cloud Logging live tail and cannot be combined with --since.
    --trace matches entries whose trace field holds the ID, such as
    projects/<project>/traces/<ID>. Other projects are not searched.
    """
    query = log_filter(
        LogQuery(
            text=text,
            since=since,
            error=error,
            follow=follow,
            run=run,
            gke=gke,
            trace=trace,
        )
    )
    project = active_project()
    if follow:
        follow_logs(log_args(project, query))
        return
    entries = history(project, query, 1000)
    if not entries:
        print(f"No matching logs in {project}.", file=sys.stderr)
    elif sys.stdout.isatty():
        browse(
            project, entries, f"{project} • Last {since or '1h'} • Latest 1,000 matches"
        )
    else:
        for entry in entries:
            print(line(entry, False))


@dataclass(frozen=True, kw_only=True)
class LogQuery:
    text: str | None = None
    since: str | None = None
    error: bool = False
    follow: bool = False
    run: str | None = None
    gke: str | None = None
    trace: str | None = None


def log_filter(search: LogQuery) -> str:
    if search.run is not None and search.gke is not None:
        fail("Choose either --run or --gke.")
    if search.trace is not None and not search.trace.strip():
        fail("--trace needs a trace ID.")
    if search.follow and search.since is not None:
        fail("--since only applies to history.")
    filters = (
        []
        if search.follow
        else [
            time_filter(
                search.since if search.since is not None else "1h", int(time.time())
            )
        ]
    )
    if search.error:
        filters.append("severity>=ERROR")
    if search.run is not None:
        filters.append(
            f'resource.type="cloud_run_revision" AND resource.labels.service_name={json.dumps(search.run, ensure_ascii=False)}'
        )
    if search.gke is not None:
        filters.append(
            f'resource.type="k8s_container" AND resource.labels.container_name={json.dumps(search.gke, ensure_ascii=False)}'
        )
    if search.trace is not None:
        filters.append(f"trace:{json.dumps(search.trace, ensure_ascii=False)}")
    if search.text:
        filters.append(json.dumps(search.text, ensure_ascii=False))
    return " AND ".join(filters)
