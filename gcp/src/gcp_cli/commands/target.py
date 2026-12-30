import os
import re
import subprocess
import sys
from collections import defaultdict
from pathlib import Path
from typing import Annotated

import typer

from gcp_cli.options import Command
from gcp_cli.runner import execute, fail
from gcp_cli.table import format_table
from gcp_cli.target import read_target, target_file, target_files, target_names

app = typer.Typer(
    help="Use a separate target per region. Set LOCATION to a region or GKE zone. "
    "Cloud SQL, Cloud Build and billing setup use the region. "
    "Project-wide commands can omit LOCATION."
)
Name = Annotated[
    str | None, typer.Argument(metavar="name", autocompletion=target_names)
]
NO_TARGETS = "No targets in ~/.config/gcp. Add one with 'gcp target add'."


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
        check=True,
    )
    projects: dict[str, str] = {}
    for line in result.stdout.splitlines():
        project, _, name = line.partition("\t")
        projects[project] = name
    return projects


def target_table(include_projects: bool = False) -> str:
    projects = list_projects() if include_projects else {}
    files = target_files()
    if not files and not projects:
        return ""
    header = ["  NAME", "PROJECT", "LOCATION", "CLUSTER"]
    if include_projects:
        header.append("PROJECT_NAME")
    rows = [header]
    selected = os.getenv("GCP_TARGET")
    used: set[str] = set()
    for path in files:
        values = read_target(path)
        project = values.project
        marker = "* " if path.stem == selected else "  "
        row = [
            marker + path.stem,
            project or "-",
            values.location or "-",
            values.cluster or "-",
        ]
        if include_projects:
            row.append(projects.get(project) or "-")
        rows.append(row)
        used.add(project)
    for project, title in projects.items():
        if project not in used:
            rows.append(["  -", project, "-", "-", title or "-"])
    return format_table(rows)


def pick(table: str, prompt: str, *options: str) -> str:
    result = subprocess.run(
        ["fzf", "--header-lines=1", "--no-multi", *options, "--prompt", prompt],
        input=table + "\n",
        stdout=subprocess.PIPE,
        text=True,
        check=True,
    )
    return result.stdout.rstrip("\n")


def pick_project() -> str:
    projects = list_projects()
    if not projects:
        fail("No projects found. Name one with --project.", 1)
    by_project: dict[str, list[str]] = defaultdict(list)
    for path in target_files():
        project = read_target(path).project
        by_project[project].append(path.stem)
    rows = [["PROJECT_ID", "NAME", "TARGETS"]]
    for project, title in projects.items():
        rows.append([project, title, ", ".join(by_project[project]) or "-"])
    return pick(format_table(rows), "GCP project > ", "--accept-nth=1")


def existing_target(name: str | None) -> Path:
    if name is None:
        table = target_table()
        if not table:
            fail(NO_TARGETS, 1)
        name = pick(
            table, "GCP target > ", "--select-1", "--delimiter= +", "--accept-nth=2"
        )
    path = target_file(name)
    if not path.is_file():
        names = target_names()
        if not names:
            fail(NO_TARGETS, 1)
        fail(f"No target named '{name}'. Targets: {' '.join(names)}", 1)
    return path


def use(
    name: Name = None,
    unset: Annotated[
        bool, typer.Option("--unset", help="Clear the selection.")
    ] = False,
) -> None:
    """Select a target for this Bash shell or clear the selection.

    Omit the name to search by name, project, location or cluster with fzf.
    Without the shell function, use prints the name. Scripts should set GCP_TARGET.
    """
    if unset:
        if name is not None:
            fail("Pass a target name or --unset, not both.")
        return
    path = existing_target(name)
    if override := os.getenv("CLOUDSDK_CORE_PROJECT"):
        project = read_target(path).project
        if project != override:
            fail(
                f"Target {path.stem} has GOOGLE_CLOUD_PROJECT={project or '<unset>'}, "
                f"but CLOUDSDK_CORE_PROJECT={override}.\n"
                "Run 'unset CLOUDSDK_CORE_PROJECT' and try again."
            )
    print(path.stem)


@app.callback(invoke_without_command=True)
def target(ctx: typer.Context) -> None:
    if ctx.invoked_subcommand is None:
        list_targets()


@app.command(
    "list", help="Show projects, locations and clusters. * marks the selected target."
)
def list_targets(
    include_projects: Annotated[
        bool,
        typer.Option(
            "--all", help="Include project names and projects with no target."
        ),
    ] = False,
) -> None:
    if table := target_table(include_projects):
        print(table)
    else:
        print(NO_TARGETS, file=sys.stderr)


def prompt_name(prompt: str) -> str:
    if sys.stdin.isatty():
        print(prompt, file=sys.stderr, end="", flush=True)
    line = sys.stdin.readline()
    if not line.endswith("\n"):
        raise SystemExit(1)
    return line[:-1]


def new_target(name: str) -> Path:
    path = target_file(name)
    if path.exists() or path.is_symlink():
        fail(f"{path} already exists. Edit it with: gcp target edit {name}", 1)
    return path


def create_target(path: Path, data: bytes) -> None:
    path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    descriptor = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(descriptor, "wb") as file:
        file.write(data)


@app.command(
    cls=Command,
    help="Create ~/.config/gcp/<name>.env from .env.example. "
    "Omit the name to enter it at a prompt that defaults to the project ID.",
)
def add(
    name: Annotated[str | None, typer.Argument(metavar="name")] = None,
    project: Annotated[
        str | None, typer.Option(help="Project ID. Omit for fzf.")
    ] = None,
) -> None:
    path = new_target(name) if name is not None else None
    if project is None:
        project = pick_project()
    if not re.fullmatch(r"[a-z][a-z0-9-]{4,28}[a-z0-9]", project):
        fail(
            "A project ID has 6 to 30 lowercase letters, digits and hyphens, "
            "starts with a letter and does not end with a hyphen."
        )
    if path is None:
        path = new_target(prompt_name(f"Target name [{project}]: ") or project)
    template = Path(".env.example").read_bytes()
    data = re.sub(
        rb"(?m)^# GOOGLE_CLOUD_PROJECT=.*",
        f"GOOGLE_CLOUD_PROJECT={project}".encode(),
        template,
    )
    create_target(path, data)
    print(f"Created {path} for the project {project}.")
    print(f"To use this target in this shell, run: gcp use {path.stem}")


@app.command(
    help="Copy a local target including secrets and DELETE_ENABLED. Never overwrite a target. "
    "Omit the source to choose with fzf and the new name to enter it at a prompt."
)
def copy(
    source: Annotated[
        str | None, typer.Argument(metavar="source", autocompletion=target_names)
    ] = None,
    name: Annotated[str | None, typer.Argument(metavar="name")] = None,
) -> None:
    original = existing_target(source)
    if name is None:
        name = prompt_name(f"New target name (copy of {original.stem}): ")
    path = new_target(name)
    create_target(path, original.read_bytes())
    print(f"Copied {original.stem} to {path}.")
    print(f"To use this target in this shell, run: gcp use {name}")


@app.command(
    help="Open ~/.config/gcp/<name>.env in vi. The name defaults to GCP_TARGET."
)
def edit(name: Name = None) -> None:
    if name is None:
        name = os.getenv("GCP_TARGET")
    if not name:
        fail(
            "No target is selected. Name one, as in 'gcp target edit dev', or choose one with gcp use."
        )
    path = target_file(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with: gcp target add {name}", 1)
    execute("vi", str(path))


@app.command(
    help="Confirm removal of only ~/.config/gcp/<name>.env. Omit the name to choose with fzf. "
    "First stop SQL services with gcp sql down and clear the selection with gcp use --unset. "
    "Cloud resources, sign-in and kubeconfig stay intact."
)
def rm(name: Name = None) -> None:
    path = existing_target(name)
    name = path.stem
    if name == os.getenv("GCP_TARGET"):
        fail(f"Target {name} is selected. Run 'gcp use --unset' before removing it.")
    project = read_target(path).project or "-"
    print(
        f"Target   {name}\nProject  {project}\nFile     ~/{path.relative_to(Path.home())}\n\n"
        f"If SQL services are running, stop them first with 'GCP_TARGET={name} gcp sql down'.\n"
        "The kubeconfig is kept. Check the context if you reuse this name.\n"
        "Remove this local target? [y/N] ",
        file=sys.stderr,
        end="",
        flush=True,
    )
    if sys.stdin.readline() not in ("y\n", "Y\n"):
        fail("Cancelled. Nothing removed.", 1)
    path.unlink()
    print(f"Removed local target {name}.")
