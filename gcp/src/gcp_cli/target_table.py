import os
import subprocess
import sys
from collections import defaultdict
from pathlib import Path

from table import format_table
from target_env import read_target

Target = tuple[str, str, str, str]


def target_files() -> list[Path]:
    directory = Path.home() / ".config/gcp"
    files = [
        path
        for path in directory.glob("*.env")
        if path.is_file()
        and not path.name.startswith(".")
        and not any(c.isspace() for c in path.name)
    ]
    return sorted(files, key=lambda path: path.stem)


def list_projects() -> dict[str, str]:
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


def project_table(targets: list[Target], projects: dict[str, str]) -> None:
    by_project: defaultdict[str, list[str]] = defaultdict(list)
    for name, project, _, _ in targets:
        by_project[project].append(name)
    rows = [("PROJECT_ID", "NAME", "TARGETS")]
    for project, title in projects.items():
        rows.append((project, title, ", ".join(by_project[project]) or "-"))
    print(format_table(rows))


def target_table(targets: list[Target], mode: str, projects: dict[str, str]) -> None:
    header = ["  NAME", "PROJECT", "LOCATION", "CLUSTER"]
    if mode == "all":
        header.append("PROJECT_NAME")
    rows = [header]
    selected = os.getenv("GCP_TARGET")
    used = set()
    for name, project, location, cluster in targets:
        marker = "* " if name == selected else "  "
        row = [marker + name, project or "-", location or "-", cluster or "-"]
        if mode == "all":
            row.append(projects.get(project) or "-")
        rows.append(row)
        used.add(project)
    for project, title in projects.items():
        if project not in used:
            rows.append(["  -", project, "-", "-", title or "-"])
    print(format_table(rows))


def main() -> None:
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
        location = values.get("LOCATION", "")
        cluster = values.get("CLUSTER_NAME", "")
        targets.append((path.stem, project, location, cluster))
    if mode == "projects":
        project_table(targets, projects)
    else:
        target_table(targets, mode, projects)


if __name__ == "__main__":
    main()
