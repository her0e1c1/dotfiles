import json
import re
import sys
from typing import Annotated

import typer

from gcp_cli.commands import logs
from gcp_cli.compose import active_project
from gcp_cli.fzf import pick
from gcp_cli.table import format_table, printable

LIMIT = 1000
UUID = re.compile(r"(?i)\b[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}\b")
REQUEST_ID = re.compile(r"""(?i)(\brequest[-_ ]?id["']?\s*[:=]\s*["']?)[\w.-]+""")
PATH = re.compile(
    r"(?<![\w/])((?:https?://[^/\s?#]+)?/[^\s?#]*)(?:\?(?:[\w.~%+=&/,:-]*[\w~%+=&/-])?)?"
)
PATH_ID = re.compile(r"/[0-9]+(?![\w-]|\.\w)")
type Key = tuple[str, str, str]
type Group = tuple[Key, list[logs.Entry]]


def normalize(message: str) -> str:
    message = REQUEST_ID.sub(r"\1:id", message)
    message = UUID.sub(":id", message)
    return PATH.sub(lambda match: PATH_ID.sub("/:id", match[1]), message)


def cause(entry: logs.Entry) -> str:
    payload = entry.get("jsonPayload") or entry.get("json_payload") or {}
    proto = entry.get("protoPayload") or entry.get("proto_payload") or {}
    head = payload.get("message") or payload.get("msg")
    detail = payload.get("error") or proto.get("status", {}).get("message")
    if not (head or payload.get("error")):
        head = logs.message(entry)
    parts = [
        value if isinstance(value, str) else json.dumps(value, ensure_ascii=False)
        for value in (head, detail)
        if value
    ]
    return printable(": ".join(parts))


def group_errors(entries: list[logs.Entry]) -> list[Group]:
    groups: dict[Key, list[logs.Entry]] = {}
    for entry in entries:
        key = (*logs.source(entry), normalize(cause(entry)))
        groups.setdefault(key, []).append(entry)
    return sorted(groups.items(), key=lambda group: len(group[1]), reverse=True)


def errors(
    text: Annotated[
        str | None, typer.Argument(help="Literal text to match across log fields.")
    ] = None,
    since: Annotated[
        str, typer.Option(help="History window such as 30m, 24h or 7d.")
    ] = "1h",
    run: Annotated[str | None, typer.Option(help="Cloud Run service name.")] = None,
    gke: Annotated[str | None, typer.Option(help="GKE container name.")] = None,
    as_json: Annotated[
        bool, typer.Option("--json", help="Print groups and truncation status as JSON.")
    ] = False,
) -> None:
    """Group ERROR and higher logs by source and message, most frequent first.

    Count the latest 1,000 matches, masking UUIDs, request IDs and numeric
    path segments and dropping query strings. Include the error field of JSON
    logs and the status message of audit logs. Select a group and an entry for details and a Logs Explorer
    link. Pipe to print the table. Times are in JST.
    """
    query = logs.log_filter(
        logs.LogQuery(text=text, since=since, error=True, run=run, gke=gke)
    )
    project = active_project()
    matches = logs.history(project, query, LIMIT + 1)
    truncated = len(matches) > LIMIT
    entries = matches[:LIMIT]
    groups = group_errors(entries)
    if as_json:
        summaries = [
            {
                "service": service,
                "resource": resource,
                "error": error,
                "count": len(items),
                "last_jst": logs.local_time(items[0]),
            }
            for (service, resource, error), items in groups
        ]
        print(
            json.dumps(
                {
                    "project": project,
                    "since": since,
                    "count": len(entries),
                    "truncated": truncated,
                    "groups": summaries,
                },
                ensure_ascii=False,
            )
        )
        return
    if not groups:
        print(f"No matching errors in {project}.", file=sys.stderr)
        return

    header = f"{project} • Last {since} • {len(entries)} errors • {len(groups)} groups"
    if truncated:
        header += f" • Latest {LIMIT:,} matches only"
    rows = [(str(len(items)), logs.local_time(items[0]), *key) for key, items in groups]
    table = format_table(
        [("COUNT", "LAST (JST)", "SERVICE", "RESOURCE", "ERROR"), *rows]
    )
    if not sys.stdout.isatty():
        print(header)
        print(table)
        return

    columns, *lines = table.splitlines()
    choices = [(items, line) for (_, items), line in zip(groups, lines, strict=True)]
    selected = pick("Error", f"{header}\n{columns}", choices, False, True)
    if selected:
        logs.browse_entries(project, selected, header)
