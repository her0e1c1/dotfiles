import os
import subprocess
import sys
from collections import defaultdict
from pathlib import Path

from table import print_table
from target_env import read_target


def target_files():
    directory = Path.home() / ".config/gcp"
    files = [
        path
        for path in directory.glob("*.env")
        if path.is_file()
        and not path.name.startswith(".")
        and not any(c.isspace() for c in path.name)
    ]
    return sorted(files, key=lambda path: path.stem)


def list_projects():
    result = subprocess.run(
        [
            "./run.sh",
            "gcloud",
            "projects",
            "list",
            "--sort-by=projectId",
            "--format=value(projectId,name)",
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        text=True,
        check=False,
    )
    if result.returncode:
        raise SystemExit(result.returncode)
    projects = {}
    for line in result.stdout.splitlines():
        project, _, name = line.partition("\t")
        projects[project] = name
    return projects


def project_table(targets, projects):
    by_project = defaultdict(list)
    for name, project, _ in targets:
        by_project[project].append(name)
    rows = [("PROJECT_ID", "NAME", "TARGETS")]
    for project, title in projects.items():
        rows.append((project, title, ", ".join(by_project[project]) or "-"))
    print_table(rows)


def target_table(targets, mode, projects):
    header = ["  NAME", "PROJECT"]
    if mode == "clusters":
        header.append("CLUSTER")
    elif mode == "all":
        header.append("PROJECT_NAME")
    rows = [header]
    selected = os.getenv("GCP_TARGET")
    used = set()
    for name, project, cluster in targets:
        marker = "* " if name == selected else "  "
        row = [marker + name, project or "-"]
        if mode == "clusters":
            row.append(cluster or "-")
        elif mode == "all":
            row.append(projects.get(project, "-"))
        rows.append(row)
        used.add(project)
    for project, title in projects.items():
        if project not in used:
            rows.append(["  -", project, title])
    print_table(rows)


def main():
    mode = sys.argv[1]
    files = target_files()
    projects = list_projects() if mode in ("all", "projects") else {}
    if mode == "projects" and not projects:
        raise SystemExit("No projects found. Name one with --project.")
    if not files and not projects:
        print(
            "No targets in ~/.config/gcp. Add one with 'gcp target add'.",
            file=sys.stderr,
        )
        raise SystemExit(0 if mode in ("list", "all") else 1)
    if mode == "names":
        for path in files:
            print(path.stem)
        return

    targets = []
    for path in files:
        values = read_target(path)
        project = values.get("GOOGLE_CLOUD_PROJECT", "")
        cluster = values.get("CLUSTER_NAME", "")
        targets.append((path.stem, project, cluster))
    if mode == "projects":
        project_table(targets, projects)
    else:
        target_table(targets, mode, projects)


if __name__ == "__main__":
    main()
