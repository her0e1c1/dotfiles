import json
import re
from datetime import UTC, datetime, timedelta, timezone
from typing import Any
from urllib.parse import quote

from gcp_cli.runner import fail

JST = timezone(timedelta(hours=9))


def time_filter(since: str, until: int) -> str:
    if not re.fullmatch(r"[1-9][0-9]*[mhd]", since):
        fail("--since takes a duration such as 30m, 24h or 7d")
    try:
        end = datetime.fromtimestamp(until, UTC)
        seconds = int(since[:-1]) * {"m": 60, "h": 3600, "d": 86400}[since[-1]]
        start = end - timedelta(seconds=seconds)
    except (OverflowError, ValueError, OSError):
        fail("time range is out of bounds")
    return f'timestamp>="{start.isoformat()}" AND timestamp<"{end.isoformat()}"'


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
