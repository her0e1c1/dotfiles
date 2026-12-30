import json
import os
import re
import shlex
import subprocess
from typing import Annotated

import typer

from .config import Target
from .display import display, table
from .runner import fail, invoke, run, worker

app = typer.Typer(
    help="List, inspect or run Cloud Build triggers in the target's DEFAULT_LOCATION."
)


def build_trigger(trigger: str, substitutions: str | None = None):
    """Run a trigger and stream its logs until the build ends."""
    worker("build", "build-trigger", trigger, *([] if substitutions is None else [substitutions]))


def scope():
    target = Target.load()
    if not target.region:
        fail(f"Set DEFAULT_LOCATION with gcp target edit {target.path.stem}.")
    if os.getenv("CLOUDSDK_CORE_PROJECT") not in (None, "", target.project):
        fail(
            f"CLOUDSDK_CORE_PROJECT differs from {target.project}. Unset it or choose another target."
        )
    return target


def flags(target):
    return [f"--project={target.project}", f"--region={target.region}", "--quiet"]


def row(item):
    event = next(
        (
            item[k]
            for k in (
                "repositoryEventConfig",
                "github",
                "developerConnectEventConfig",
                "bitbucketServerTriggerConfig",
            )
            if item.get(k)
        ),
        {},
    )
    template = item.get("triggerTemplate", {})
    source = item.get("sourceToBuild", {})
    repo = (
        event.get("repository")
        or event.get("gitRepositoryLink")
        or event.get("name")
        or event.get("repoSlug")
        or template.get("repoName")
        or source.get("repository")
        or source.get("uri")
        or "-"
    )
    match = event.get("push") or event.get("pullRequest") or template
    ref = (
        match.get("branch")
        or match.get("tag")
        or match.get("branchName")
        or match.get("tagName")
        or source.get("ref")
        or "-"
    )
    if match.get("invertRegex"):
        ref = "except " + ref
    columns = (
        item.get("name") or item["id"],
        repo.split("/")[-1],
        ref,
        "DISABLED" if item.get("disabled") else "ENABLED",
    )
    return tuple(map(display, columns))


def rows(target, enabled_only=False):
    result = run(
        "gcloud",
        "builds",
        "triggers",
        "list",
        *flags(target),
        "--sort-by=name",
        "--format=json",
        stdin=subprocess.DEVNULL,
        capture=True,
    )
    return [
        row(item)
        for item in json.loads(result.stdout)
        if not enabled_only or not item.get("disabled")
    ]


def complete_name(ctx: typer.Context, incomplete: str):
    if not os.getenv("GCP_TARGET"):
        return []
    try:
        return [
            name
            for name, *_ in rows(scope(), ctx.info_name == "run")
            if name.startswith(incomplete)
        ]
    except typer.Exit:
        return []


def listing(items):
    return table([("NAME", "REPOSITORY", "REF", "STATUS"), *items])


def pick(target):
    enabled = rows(target, True)
    if not enabled:
        fail(f"No enabled triggers in {target.project} ({target.region}).")
    env = os.environ.copy()
    env.pop("FZF_DEFAULT_OPTS", None)
    env.pop("FZF_DEFAULT_OPTS_FILE", None)
    return invoke(
        "fzf",
        f"--header={target.project} / {target.region}",
        "--header-lines=1",
        "--no-multi",
        "--no-select-1",
        "--accept-nth=1",
        "--prompt",
        "Trigger > ",
        env=env,
        input=listing(enabled),
        capture=True,
    ).stdout.strip()


def arguments(target, name):
    if not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9-]*", name):
        fail("Pass a trigger name or ID in the selected target.")
    return [name, *flags(target)]


@app.callback(invoke_without_command=True)
def trigger(ctx: typer.Context):
    if ctx.invoked_subcommand is None:
        list_triggers()


@app.command("list")
def list_triggers():
    """List all triggers, including disabled ones, with their repositories and ref patterns."""
    target = scope()
    typer.echo(
        f"Project  {target.project}\nRegion   {target.region}\n\n{listing(rows(target))}", nl=False
    )


@app.command()
def show(name: Annotated[str, typer.Argument(autocompletion=complete_name)]):
    """Show the Cloud Build configuration of a trigger."""
    run("gcloud", "builds", "triggers", "describe", *arguments(scope(), name))


class TriggerRun(typer.core.TyperCommand):
    def shell_complete(self, ctx, incomplete):
        return super().shell_complete(ctx, incomplete or "--")


@app.command("run", cls=TriggerRun)
def run_trigger(
    name: Annotated[
        str | None,
        typer.Argument(
            autocompletion=complete_name, help="Omit to choose an enabled trigger with fzf."
        ),
    ] = None,
    branch: str | None = None,
    tag: str | None = None,
    sha: str | None = None,
    substitutions: str | None = None,
    dry_run: Annotated[
        bool,
        typer.Option(
            "--dry-run", help="Print the command including substitutions without starting a build."
        ),
    ] = False,
):
    """Stream logs and wait up to 60 minutes. Use at most one of --branch, --tag and --sha."""
    target = scope()
    revision = [
        (k, v) for k, v in (("branch", branch), ("tag", tag), ("sha", sha)) if v is not None
    ]
    if len(revision) > 1 or any(not v for k, v in revision):
        fail("Specify at most one non-empty branch, tag or commit.")
    args = arguments(target, pick(target) if name is None else name)
    args.extend(f"--{k}={v}" for k, v in revision)
    if substitutions is not None:
        args.append(f"--substitutions={substitutions}")
    if dry_run:
        typer.echo(shlex.join(["gcloud", "builds", "triggers", "run", *args]))
        return
    env = os.environ.copy()
    env.pop("CLOUDSDK_CORE_PROJECT", None)
    worker("build", "run", *args, env=env)
