import re
from typing import Annotated

import typer

from gcp_cli.commands.delete import batch, resources
from gcp_cli.commands.delete.guard import Scope, stop

app = typer.Typer(
    help="Preview deletions for the target selected with gcp use. Requires DELETE_ENABLED=ON in the target file. "
    "Use --execute to confirm in a terminal. Project and default network deletion also require the project ID."
)
Execute = Annotated[
    bool, typer.Option("--execute", help="Confirm and delete the previewed resources.")
]


def complete_uri(incomplete: str) -> list[str]:
    return ["gs://"] if "gs://".startswith(incomplete) else []


Uri = Annotated[str, typer.Argument(autocompletion=complete_uri)]


def storage(mode: str, uri: str, pattern: str, execute: bool) -> None:
    if any(char in uri for char in "*?#["):
        stop("Specify a literal URI without wildcards or a generation.")
    if not uri.isprintable() or not re.fullmatch(pattern, uri):
        stop(f"gcs-{mode} does not accept {uri}")
    resources.gcs(Scope.resolve(execute), mode, uri)


@app.command(help="Delete one exact Cloud Storage object.")
def gcs_object(uri: Uri, execute: Execute = False) -> None:
    storage("object", uri, r"gs://[^/]+/.*[^/]", execute)


@app.command(help="Delete objects under a Cloud Storage prefix ending in /.")
def gcs_prefix(uri: Uri, execute: Execute = False) -> None:
    storage("prefix", uri, r"gs://[^/]+/[^/].*/", execute)


@app.command(help="Delete a bucket and all object versions.")
def gcs_bucket(uri: Uri, execute: Execute = False) -> None:
    storage("bucket", uri, r"gs://[^/]+/?", execute)


@app.command(help="Delete the entire selected project.")
def project(execute: Execute = False) -> None:
    resources.project(Scope.resolve(execute))


@app.command(
    help="Delete default firewall rules, then the default VPC and automatic subnets. Rules stay deleted if VPC deletion fails."
)
def default_network(execute: Execute = False) -> None:
    resources.default_network(Scope.resolve(execute))


@app.command(help="Delete all Artifact Registry repositories and their contents.")
def artifacts(execute: Execute = False) -> None:
    batch.artifacts(Scope.resolve(execute))


@app.command(help="Delete all subscriptions followed by all topics.")
def pubsub(execute: Execute = False) -> None:
    batch.pubsub(Scope.resolve(execute))


@app.command(help="Delete all global and regional secrets and versions.")
def secretmanager(execute: Execute = False) -> None:
    batch.secretmanager(Scope.resolve(execute))


@app.command(help="Delete all Cloud Run services and jobs.")
def cloudrun(execute: Execute = False) -> None:
    batch.cloudrun(Scope.resolve(execute))
