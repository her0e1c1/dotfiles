import os
import re
import subprocess
import sys
from pathlib import Path
from typing import Annotated

import typer

from .config import names, target_path, values
from .display import table
from .runner import ROOT, fail, invoke, run

app = typer.Typer(help="List, add, edit or remove local targets in ~/.config/gcp.")
NO_TARGETS = "No targets in ~/.config/gcp. Add one with 'gcp target add'."


def complete_name(incomplete: str) -> list[str]:
    return [name for name in names() if name.startswith(incomplete)]


def targets():
    for name in names():
        env = values(target_path(name))
        yield name, env.get("GOOGLE_CLOUD_PROJECT") or "-", env.get("CLUSTER_NAME") or "-"


def marked(name: str) -> str:
    return ("* " if name == os.getenv("GCP_TARGET") else "  ") + name


def projects() -> dict[str, str]:
    result = run(
        "gcloud",
        "projects",
        "list",
        "--sort-by=projectId",
        "--format=value(projectId,name)",
        stdin=subprocess.DEVNULL,
        capture=True,
    )
    return {
        line.partition("\t")[0]: line.partition("\t")[2]
        for line in result.stdout.splitlines()
        if line
    }


def pick(rows: list[tuple[str, ...]], prompt: str, *options: str) -> str:
    choice = invoke(
        "fzf",
        "--header-lines=1",
        "--no-multi",
        *options,
        "--prompt",
        prompt,
        input=table(rows),
        capture=True,
    )
    return choice.stdout.rstrip("\n")


def pick_project() -> str:
    available = projects()
    if not available:
        fail("No projects found. Name one with --project.", 1)
    by_project: dict[str, list[str]] = {}
    for name, project, _ in targets():
        by_project.setdefault(project, []).append(name)
    rows = [("PROJECT_ID", "NAME", "TARGETS")]
    for project, name in available.items():
        rows.append((project, name, ", ".join(by_project.get(project, [])) or "-"))
    return pick(rows, "GCP project > ", "--accept-nth=1")


def choose_target(name: str | None) -> Path:
    if name is None:
        rows = [(marked(name), project, cluster) for name, project, cluster in targets()]
        if not rows:
            fail(NO_TARGETS, 1)
        name = pick(
            [("  NAME", "PROJECT", "CLUSTER"), *rows],
            "GCP target > ",
            "--select-1",
            "--delimiter= +",
            "--accept-nth=2",
        )
    path = target_path(name)
    if not path.is_file():
        available = " ".join(names())
        fail(f"No target named '{name}'. Targets: {available}" if available else NO_TARGETS, 1)
    return path


def use(
    name: Annotated[
        str | None,
        typer.Argument(
            autocompletion=complete_name,
            help="Search by name, project or cluster with fzf if omitted.",
        ),
    ] = None,
    unset: Annotated[bool, typer.Option("--unset", help="Clear the selection.")] = False,
):
    """Select a target for this Bash shell. Without the shell function, print only its name."""
    if unset:
        if name is not None:
            fail("Pass a target name or --unset, not both.")
        return
    path = choose_target(name)
    override = os.getenv("CLOUDSDK_CORE_PROJECT")
    if override:
        project = values(path).get("GOOGLE_CLOUD_PROJECT")
        if project != override:
            fail(
                f"Target {path.stem} has GOOGLE_CLOUD_PROJECT={project or '<unset>'}, "
                f"but CLOUDSDK_CORE_PROJECT={override}.\nRun 'unset CLOUDSDK_CORE_PROJECT' and try again."
            )
    typer.echo(path.stem)


@app.callback(invoke_without_command=True)
def target(ctx: typer.Context):
    if ctx.invoked_subcommand is None:
        list_targets()


@app.command("list")
def list_targets(
    show_all: Annotated[
        bool, typer.Option("--all", help="Include project names and projects without targets.")
    ] = False,
):
    """List targets and projects. The current target is marked with *."""
    available = projects() if show_all else {}
    rows: list[tuple[str, ...]] = [("  NAME", "PROJECT")]
    if show_all:
        rows[0] += ("PROJECT_NAME",)
    used = set()
    for name, project, _ in targets():
        used.add(project)
        row = (marked(name), project)
        rows.append((*row, available.get(project, "-")) if show_all else row)
    for project, title in available.items():
        if project not in used:
            rows.append(("  -", project, title))
    if len(rows) == 1:
        typer.echo(NO_TARGETS, err=True)
    else:
        typer.echo(table(rows), nl=False)


def new_target(name: str) -> Path:
    path = target_path(name)
    if path.exists():
        fail(f"{path} already exists. Edit it with: gcp target edit {name}", 1)
    return path


@app.command()
def add(
    name: Annotated[
        str | None, typer.Argument(help="Defaults to a prompt with the project ID.")
    ] = None,
    project: Annotated[
        str | None, typer.Option(help="Choose from your projects with fzf if omitted.")
    ] = None,
):
    """Create ~/.config/gcp/<name>.env from .env.example."""
    if name is not None:
        path = new_target(name)
    if project is None:
        project = pick_project()
    if not re.fullmatch(r"[a-z][a-z0-9-]{4,28}[a-z0-9]", project):
        fail(
            "A project ID has 6 to 30 lowercase letters, digits and hyphens, "
            "starts with a letter and does not end with a hyphen."
        )
    if name is None:
        name = typer.prompt("Target name", default=project)
        path = new_target(name)
    template = (ROOT / ".env.example").read_text()
    path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with os.fdopen(os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600), "w") as file:
        file.write(
            re.sub(r"(?m)^# GOOGLE_CLOUD_PROJECT=.*", f"GOOGLE_CLOUD_PROJECT={project}", template)
        )
    typer.echo(f"Created {path} for the project {project}.")
    typer.echo(f"To use this target in this shell, run: gcp use {name}")


@app.command()
def edit(
    name: Annotated[
        str | None, typer.Argument(autocompletion=complete_name, help="Defaults to GCP_TARGET.")
    ] = None,
):
    """Open ~/.config/gcp/<name>.env in vi."""
    name = name or os.getenv("GCP_TARGET")
    if not name:
        fail(
            "No target is selected. Name one, as in 'gcp target edit dev', or choose one with gcp use."
        )
    path = target_path(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with: gcp target add {name}", 1)
    invoke("vi", path)


@app.command()
def rm(
    name: Annotated[
        str | None,
        typer.Argument(autocompletion=complete_name, help="Omit to choose with fzf."),
    ] = None,
):
    """Remove only ~/.config/gcp/<name>.env. Stop SQL services first with gcp sql-down."""
    path = choose_target(name)
    if path.stem == os.getenv("GCP_TARGET"):
        fail(f"Target {path.stem} is selected. Run 'gcp use --unset' before removing it.")
    project = values(path).get("GOOGLE_CLOUD_PROJECT") or "-"
    typer.echo(
        f"Target   {path.stem}\nProject  {project}\nFile     ~/.config/gcp/{path.name}\n\n"
        f"If SQL services are running, stop them first with 'GCP_TARGET={path.stem} gcp sql-down'.\n"
        "The kubeconfig is kept. Check the context if you reuse this name.\n"
        "Remove this local target? [y/N] ",
        err=True,
        nl=False,
    )
    if sys.stdin.readline() not in {"y\n", "Y\n"}:
        fail("Cancelled. Nothing removed.", 1)
    path.unlink()
    typer.echo(f"Removed local target {path.stem}.")
