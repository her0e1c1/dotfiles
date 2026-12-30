from typing import Annotated

import typer

from gcp_cli.options import non_option
from gcp_cli.runner import ROOT, execute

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
    execute("./run.sh", "bash", "container/pubsub.sh", topic)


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
    args = ["--all"] if all_types else []
    if service:
        args.append(f"--service={service[0]}")
    execute("./run.sh", "container/resources.py", *args)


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

    Run gcp setup billing first.
    """
    args = []
    if month is not None:
        args.append(f"--month={month}")
    if limit is not None:
        args.append(f"--limit={limit}")
    execute("./run.sh", "bash", "container/billing.sh", "costs", *args)


def dev() -> None:
    """Open Bash in the gcloud container in the current directory."""
    execute(str(ROOT / "run.sh"), "bash")
