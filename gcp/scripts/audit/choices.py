import json
import os
import re
import subprocess
import sys
import time
from collections import Counter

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


def read_entries(since, until, limit):
    if sys.stderr.isatty():
        print(
            f"Reading Admin Activity for the last {since} (up to {limit} entries)...",
            file=sys.stderr,
        )
    command = [
        "./run.sh",
        "scripts/audit/read.py",
        f"--since={since}",
        f"--until={until}",
        f"--limit={limit}",
    ]
    response = subprocess.run(
        command, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, check=False
    )
    if response.returncode:
        raise SystemExit(response.returncode)
    report = json.loads(response.stdout)
    if not report["entries"]:
        print(
            f"No Admin Activity logs found in {report['project']} in the last {since}. Try a longer --since."
        )
        raise SystemExit(0)
    return report


def title(group):
    if "service" in group:
        service = group["service"]
        name = SERVICES.get(service.removesuffix(".googleapis.com"))
        return f"{name}  {service}" if name else service
    if "resource" in group:
        resource = group["resource"]
        short = resource.rsplit("/", 1)[-1] if "/" in resource else ""
        return "  ".join(filter(None, (short, group["location"], resource)))
    return group["method"]


def groups(entries, fields, plural):
    counts = Counter(tuple(entry[field] for field in fields) for entry in entries)
    choices = [({}, f"All {plural} ({len(entries)})")]
    for key, count in counts.items():
        group = dict(zip(fields, key))
        choices.append((group, f"{title(group)} ({count})"))
    return choices


def history(entry, filters):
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


def picker_header(report, since, limit, filters):
    header = f"{report['project']}  •  Last {since}"
    if report["more"]:
        header += f"  •  Latest {limit} entries only  •  Ctrl-L: load more"
    parts = [filters.get(k) for k in ("service", "location", "resource", "method")]
    context = "  /  ".join(filter(None, parts))
    return f"{header}\n{context}" if context else header


def pick(prompt, header, choices, more, keep_order):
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
        command, input=rows.encode(), stdout=subprocess.PIPE, check=False
    )
    if response.returncode:
        raise SystemExit(response.returncode)
    selected = response.stdout.strip()
    if selected == b"more":
        return None
    return choices[int(selected)][0]


def show(project, entry):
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


def main():
    since = os.getenv("usage_since", "24h")
    if not re.fullmatch(r"[1-9][0-9]*[mhd]", since):
        print(
            "Use --since with a positive duration such as 30m, 24h or 7d.",
            file=sys.stderr,
        )
        raise SystemExit(2)
    until = int(time.time())
    limit = 1000
    report = read_entries(since, until, limit)
    filters = {}
    steps = [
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
            if fields:
                choices = groups(entries, fields, plural)
            else:
                choices = [(entry, history(entry, filters)) for entry in entries]
            header = picker_header(report, since, limit, filters)
            selected = pick(
                prompt, header, choices, report["more"], keep_order=not fields
            )
            if selected is not None:
                break
            limit *= 2
            report = read_entries(since, until, limit)
        if not fields:
            show(report["project"], selected)
            return
        filters.update(selected)


if __name__ == "__main__":
    main()
