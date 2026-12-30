from __future__ import annotations

import json
import os
import re
import shlex
import subprocess
from dataclasses import dataclass
from typing import Annotated, Any

import typer
from typer._click import Context
from typer.core import CompletionItem

from gcp_cli.options import Command
from gcp_cli.runner import execute, fail
from gcp_cli.table import format_table
from gcp_cli.target import region_for_location, target_file
from gcp_cli.target_env import read_target

app = typer.Typer(
    help="Use the project and region of the selected target. Defaults to list."
)
CONTROL = re.compile(r"[\x00-\x1f\x7f-\x9f]")


def first_defined[T](*values: T | None) -> T:
    for value in values:
        if value is not None and value is not False:
            return value
    raise SystemExit("Missing trigger name and ID.")


def row(trigger: dict[str, Any]) -> tuple[str, str, str, str]:
    event = first_defined(
        trigger.get("repositoryEventConfig"),
        trigger.get("github"),
        trigger.get("developerConnectEventConfig"),
        trigger.get("bitbucketServerTriggerConfig"),
        {},
    )
    template = trigger.get("triggerTemplate") or {}
    source = trigger.get("sourceToBuild") or {}
    repository = first_defined(
        event.get("repository"),
        event.get("gitRepositoryLink"),
        event.get("name"),
        event.get("repoSlug"),
        template.get("repoName"),
        source.get("repository"),
        source.get("uri"),
        "-",
    )
    revision = first_defined(event.get("push"), event.get("pullRequest"), template)
    ref = first_defined(
        revision.get("branch"),
        revision.get("tag"),
        revision.get("branchName"),
        revision.get("tagName"),
        source.get("ref"),
        "-",
    )
    if revision.get("invertRegex"):
        ref = "except " + ref
    name = first_defined(trigger.get("name"), trigger.get("id"))
    status = "DISABLED" if trigger.get("disabled") else "ENABLED"
    return name, repository.rsplit("/", 1)[-1], ref, status


@dataclass(frozen=True)
class Scope:
    project: str
    region: str

    @property
    def flags(self) -> list[str]:
        return [f"--project={self.project}", f"--region={self.region}", "--quiet"]


def scope() -> Scope:
    name = os.getenv("GCP_TARGET", "")
    path = target_file(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with gcp target add {name}.")
    values = read_target(path)
    project = values.get("GOOGLE_CLOUD_PROJECT")
    region = region_for_location(values.get("LOCATION", ""))
    if not project or not region:
        fail(f"Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit {name}.")
    if os.getenv("CLOUDSDK_CORE_PROJECT") not in (None, "", project):
        fail(
            f"CLOUDSDK_CORE_PROJECT differs from {project}. Unset it or choose another target."
        )
    os.environ.pop("CLOUDSDK_CORE_PROJECT", None)
    return Scope(project, region)


def triggers(selected: Scope, *, enabled: bool = False) -> list[list[str]]:
    result = subprocess.run(
        [
            "./run.sh",
            "gcloud",
            "builds",
            "triggers",
            "list",
            *selected.flags,
            "--sort-by=name",
            "--format=json",
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        check=True,
    )
    if not result.stdout.strip():
        return []
    return [
        [CONTROL.sub(" ", cell) for cell in row(item)]
        for item in json.loads(result.stdout)
        if not enabled or item.get("disabled") is not True
    ]


def complete_name(ctx: typer.Context, incomplete: str) -> list[str]:
    if not os.getenv("GCP_TARGET"):
        return []
    rows = triggers(scope(), enabled=ctx.info_name == "run")
    return [line[0] for line in rows if line[0].startswith(incomplete)]


def table(selected: Scope, *, enabled: bool = False) -> str:
    rows = triggers(selected, enabled=enabled)
    if enabled and not rows:
        fail(f"No enabled triggers in {selected.project} ({selected.region}).")
    return format_table([["NAME", "REPOSITORY", "REF", "STATUS"], *rows])


def pick(selected: Scope) -> str:
    env = os.environ.copy()
    env.pop("FZF_DEFAULT_OPTS", None)
    env.pop("FZF_DEFAULT_OPTS_FILE", None)
    result = subprocess.run(
        [
            "fzf",
            f"--header={selected.project} / {selected.region}",
            "--header-lines=1",
            "--no-multi",
            "--no-select-1",
            "--accept-nth=1",
            "--prompt",
            "Trigger > ",
        ],
        input=table(selected, enabled=True) + "\n",
        text=True,
        env=env,
        stdout=subprocess.PIPE,
        check=True,
    )
    return result.stdout.rstrip("\n")


def validate_name(name: str) -> None:
    if not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9-]*", name):
        fail("Pass a trigger name or ID in the selected target.")


@app.callback(invoke_without_command=True)
def trigger(ctx: typer.Context) -> None:
    if ctx.invoked_subcommand is None:
        list_triggers()


@app.command("list")
def list_triggers() -> None:
    """List all triggers, including disabled ones, with repositories and ref patterns."""
    selected = scope()
    print(f"Project  {selected.project}\nRegion   {selected.region}\n")
    print(table(selected))


@app.command()
def show(name: Annotated[str, typer.Argument(autocompletion=complete_name)]) -> None:
    """Show the Cloud Build configuration of a trigger by name or ID."""
    validate_name(name)
    execute(
        "./run.sh", "gcloud", "builds", "triggers", "describe", name, *scope().flags
    )


class RunCommand(Command):
    def shell_complete(self, ctx: Context, incomplete: str) -> list[CompletionItem]:
        return super().shell_complete(ctx, incomplete or "--")


@app.command(cls=RunCommand)
def run(
    name: Annotated[
        str | None,
        typer.Argument(
            autocompletion=complete_name,
            help="Trigger name or ID. Omit to choose an enabled trigger with fzf.",
        ),
    ] = None,
    branch: Annotated[
        list[str] | None, typer.Option(metavar="REF", help="Build this branch.")
    ] = None,
    tag: Annotated[
        list[str] | None, typer.Option(metavar="REF", help="Build this tag.")
    ] = None,
    sha: Annotated[
        list[str] | None, typer.Option(metavar="REF", help="Build this commit.")
    ] = None,
    substitutions: Annotated[
        str | None, typer.Option(help="Override values, for example _ENV=dev,_TAG=v1.")
    ] = None,
    dry_run: Annotated[
        bool,
        typer.Option(
            "--dry-run",
            help="Print the command including substitution values without starting a build.",
        ),
    ] = False,
) -> None:
    """Start a build, stream logs and wait up to 60 minutes for the result.

    Specify at most one of --branch, --tag and --sha.
    """
    revisions = [
        (key, value)
        for key, values in (("branch", branch), ("tag", tag), ("sha", sha))
        for value in values or []
    ]
    if len(revisions) > 1:
        fail("Specify at most one of --branch, --tag and --sha.")
    if revisions and not revisions[0][1]:
        fail("Specify a non-empty branch, tag or commit.")
    selected = scope()
    if name is None:
        name = pick(selected)
    validate_name(name)
    args = [name, *selected.flags, *(f"--{key}={value}" for key, value in revisions)]
    if substitutions is not None:
        args.append(f"--substitutions={substitutions}")
    if dry_run:
        print(shlex.join(["gcloud", "builds", "triggers", "run", *args]))
        return
    execute("./run.sh", "bash", "container/cloudbuild.sh", *args)
