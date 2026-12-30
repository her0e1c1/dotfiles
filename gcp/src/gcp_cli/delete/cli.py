import os
import sys
from typing import Annotated

import typer
from typer.core import TyperGroup

from ..runner import worker


class DeleteGroup(TyperGroup):
    def parse_args(self, ctx, args):
        if "--" in args or ":::" in args or "--execute" in args[:-1]:
            ctx.fail("Only one deletion may be requested. Put --execute last.")
        return super().parse_args(ctx, args)


app = typer.Typer(
    cls=DeleteGroup,
    name="google_cloud_platform_delete",
    invoke_without_command=True,
    add_completion=False,
    pretty_exceptions_enable=False,
    context_settings={"help_option_names": ["-h", "--help"]},
    help=(
        "Preview deletion for the target selected by gcp use. "
        "Previews and deletions require DELETE_ENABLED=ON in ~/.config/gcp/NAME.env. "
        "With --execute, confirm in a terminal. For project and default-network, "
        "type the exact project ID first. Batch operations ask once for all listed items."
    ),
)

Execute = Annotated[
    bool, typer.Option("--execute", help="Confirm deletion in a terminal after the preview.")
]


@app.callback()
def help_if_empty(ctx: typer.Context):
    if not ctx.invoked_subcommand:
        typer.echo(ctx.get_help())


def run(ctx: typer.Context, execute: bool, *args: str):
    if not os.getenv("GCP_TARGET"):
        ctx.fail("No target is selected. Choose one with gcp use.")
    if os.getenv("CLOUDSDK_CORE_PROJECT") or os.getenv("CLOUDSDK_ACTIVE_CONFIG_NAME"):
        ctx.fail("Unset CLOUDSDK_CORE_PROJECT and CLOUDSDK_ACTIVE_CONFIG_NAME before deleting.")
    if execute:
        if not (sys.stdin.isatty() and sys.stdout.isatty()):
            ctx.fail("--execute requires a terminal for both input and output.")
        args += ("--execute",)
    worker("delete", ctx.info_name, *args)


@app.command("gcs-object", help="Preview deletion of one exact Cloud Storage object.")
@app.command("gcs-prefix", help="Preview deletion under a prefix ending in /.")
@app.command(
    "gcs-bucket",
    help="Preview deletion of all object versions and the bucket itself. Use gs://bucket or gs://bucket/.",
)
def storage(ctx: typer.Context, uri: str, execute: Execute = False):
    if not uri.startswith("gs://"):
        ctx.fail("Expected gs://bucket[/path].")
    run(ctx, execute, uri)


@app.command("project", help="Preview deletion of the entire selected project.")
@app.command(
    "default-network",
    help="Preview deletion of the default auto mode VPC, its subnets and firewall rules. Deleted rules stay deleted if VPC deletion fails.",
)
@app.command(
    "artifacts", help="Preview deletion of all Artifact Registry repositories and their contents."
)
@app.command("pubsub", help="Preview deletion of all Pub/Sub subscriptions followed by all topics.")
@app.command(
    "secretmanager", help="Preview deletion of all Secret Manager secrets and their versions."
)
@app.command(
    "cloudrun", help="Preview deletion of all Cloud Run services and jobs across all regions."
)
def resources(ctx: typer.Context, execute: Execute = False):
    run(ctx, execute)
