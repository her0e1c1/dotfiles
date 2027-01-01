from typing import Annotated

import typer

from gcp_cli.billing import show_costs
from gcp_cli.compose import exec_cloud
from gcp_cli.options import non_option
from gcp_cli.resources import show_resources
from gcp_cli.streaming import listen as listen_topic

pubsub = typer.Typer(help="Listen to messages on a Pub/Sub topic.")


@pubsub.command()
def listen(
    topic: Annotated[
        str,
        typer.Argument(
            help="Topic ID or a full name such as projects/foo/topics/events."
        ),
    ],
) -> None:
    """Print messages until stopped. The temporary subscription is removed on exit."""
    if not topic or topic.startswith("-"):
        raise typer.BadParameter("Provide a topic ID or full topic name.")
    listen_topic(topic)


def resources(
    all_types: Annotated[
        int,
        typer.Option(
            "--all", count=True, show_default=False, help="Show every searchable type."
        ),
    ] = 0,
    service: Annotated[
        list[str] | None,
        typer.Option(
            parser=non_option,
            metavar="NAME",
            help="Show one service, e.g. compute or apps.k8s.io.",
        ),
    ] = None,
) -> None:
    """Summarize common resources across locations, including stopped instances.

    Run gcp setup resources to enable Cloud Asset. Recent changes may take time to appear.
    """
    if all_types + len(service or []) > 1:
        raise typer.BadParameter("Pass --all or a single --service.")
    show_resources(service[0] if service else None, bool(all_types))


def billing(
    month: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            metavar="YYYY-MM",
            help="Invoice month. Defaults to the current month in Pacific time.",
        ),
    ] = None,
    limit: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            metavar="N",
            help="Number of resources to show. Defaults to 50.",
        ),
    ] = None,
) -> None:
    """Show resources by net cost from the detailed BigQuery export.

    Run gcp setup billing first. If the export table is missing, show how to enable it.
    """
    show_costs(month, limit)


def dev() -> None:
    """Open Bash in the gcloud container in the current directory."""
    exec_cloud("bash")
