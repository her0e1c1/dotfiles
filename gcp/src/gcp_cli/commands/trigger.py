import json
import os
import re
import shlex
import subprocess
import sys
import time
from dataclasses import dataclass
from typing import Annotated, Any

import typer

from gcp_cli.compose import gcloud, settings
from gcp_cli.fzf import fzf
from gcp_cli.options import non_option, single_value
from gcp_cli.runner import fail
from gcp_cli.streaming import interrupted, stream_gcloud
from gcp_cli.table import format_table
from gcp_cli.target import read_target, region_for_location, target_file

app = typer.Typer(
    help="Use the project and region of the selected target. Defaults to list."
)


CONTROL = re.compile(r"[\x00-\x1f\x7f-\x9f]")


BUILD_TIMEOUT = 3600


@dataclass(frozen=True)
class Scope:
    project: str
    region: str

    @property
    def flags(self) -> list[str]:
        return [f"--project={self.project}", f"--region={self.region}", "--quiet"]


def wait_for_build(build_id: str, scope: Scope) -> None:
    deadline = time.monotonic() + BUILD_TIMEOUT
    try:
        stream_gcloud(
            "beta",
            "builds",
            "log",
            build_id,
            *scope.flags,
            "--stream",
            deadline=deadline,
        )
    except subprocess.CalledProcessError:
        print(
            f"Warning: could not stream the logs of build {build_id}. Waiting for its final status.",
            file=sys.stderr,
        )
    while time.monotonic() < deadline:
        try:
            status = stream_gcloud(
                "builds",
                "describe",
                build_id,
                *scope.flags,
                "--format=value(status)",
                deadline=deadline,
                capture=True,
            )
        except subprocess.CalledProcessError:
            fail(f"Could not get the status of build: {build_id}", 1)
        if status == "SUCCESS":
            print(f"Build succeeded: {build_id}")
            return
        if status not in {"STATUS_UNKNOWN", "PENDING", "QUEUED", "WORKING"}:
            fail(f"Build finished with status={status}: {build_id}", 1)
        time.sleep(max(0, min(10, deadline - time.monotonic())))
    raise subprocess.TimeoutExpired("gcloud builds describe", BUILD_TIMEOUT)


def build(
    project: str, region: str, name: str, *options: str, dry_run: bool = False
) -> None:
    scope = Scope(project, region)
    args = ["builds", "triggers", "run", name, *scope.flags, *options]
    if dry_run:
        print(shlex.join(gcloud.command(*args)))
        return
    values = settings("CLOUDSDK_CORE_PROJECT", "LOCATION")
    if project != values["CLOUDSDK_CORE_PROJECT"] or region != region_for_location(
        values["LOCATION"]
    ):
        fail("The target project or region changed. Choose the trigger again.", 1)
    build_id = gcloud.output(*args, "--format=value(metadata.build.id)")
    if not build_id:
        fail("Cloud Build returned no build ID.", 1)
    print(f"Started build: {build_id}", flush=True)
    with interrupted():
        try:
            wait_for_build(build_id, scope)
        except subprocess.TimeoutExpired:
            fail(f"Timed out after 60 minutes waiting for build: {build_id}", 124)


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


def scope() -> Scope:
    name = os.getenv("GCP_TARGET", "")
    path = target_file(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with gcp target add {name}.")
    values = read_target(path)
    project = values.project
    region = values.region
    if not project or not region:
        fail(f"Set GOOGLE_CLOUD_PROJECT and LOCATION with gcp target edit {name}.")
    return Scope(project, region)


def triggers(selected: Scope, *, enabled: bool = False) -> list[list[str]]:
    result = gcloud.output(
        "builds",
        "triggers",
        "list",
        *selected.flags,
        "--sort-by=name",
        "--format=json",
    )
    if not result.strip():
        return []
    return [
        [CONTROL.sub(" ", cell) for cell in row(item)]
        for item in json.loads(result)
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
    return fzf(
        table(selected, enabled=True) + "\n",
        f"--header={selected.project} / {selected.region}",
        "--header-lines=1",
        "--no-select-1",
        "--accept-nth=1",
        "--prompt",
        "Trigger > ",
        env=env,
    )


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
    gcloud.exec("builds", "triggers", "describe", name, *scope().flags)


@app.command()
def run(
    name: Annotated[
        str | None,
        typer.Argument(
            autocompletion=complete_name,
            help="Trigger name or ID. Omit to choose an enabled trigger with fzf.",
        ),
    ] = None,
    *,
    branch: Annotated[
        list[str] | None,
        typer.Option(parser=non_option, metavar="REF", help="Build this branch."),
    ] = None,
    tag: Annotated[
        list[str] | None,
        typer.Option(parser=non_option, metavar="REF", help="Build this tag."),
    ] = None,
    sha: Annotated[
        list[str] | None,
        typer.Option(parser=non_option, metavar="REF", help="Build this commit."),
    ] = None,
    substitutions: Annotated[
        list[str] | None,
        typer.Option(
            parser=non_option,
            callback=single_value,
            metavar="KEY=VALUE",
            help="Override values, for example _ENV=dev,_TAG=v1.",
        ),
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
    selected = scope()
    if name is None:
        name = pick(selected)
    validate_name(name)
    args = [f"--{key}={value}" for key, value in revisions]
    if substitutions:
        args.append(f"--substitutions={substitutions[0]}")
    build(selected.project, selected.region, name, *args, dry_run=dry_run)
