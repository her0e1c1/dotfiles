import os
import secrets
import subprocess
import sys
import time
from typing import Annotated

import typer

from gcp_cli import compose
from gcp_cli.compose import active_project, gcloud
from gcp_cli.streaming import interrupted, stream_gcloud

app = typer.Typer(help="Listen to messages on a Pub/Sub topic.")


@app.command()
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
    name = topic.rsplit("/", 1)[-1][:200]
    subscription = f"listen-{name}-{secrets.token_hex(16)}"
    project = active_project()
    env = os.environ.copy()
    env.pop("GCP_TARGET", None)
    base = [f"--project={project}", "pubsub", "subscriptions"]
    with interrupted():
        stream_gcloud(
            *base,
            "create",
            subscription,
            "--topic",
            topic,
            "--expiration-period=1d",
            "--message-retention-duration=10m",
            env=env,
        )
        try:
            while True:
                stream_gcloud(
                    *base,
                    "pull",
                    subscription,
                    "--auto-ack",
                    "--limit=100",
                    "--format=value(message.data.decode(base64).decode(utf-8))",
                    env=env,
                )
                time.sleep(1)
        finally:
            try:
                command = gcloud.command(
                    *base,
                    "delete",
                    subscription,
                    "--quiet",
                )
                compose.invoke(
                    *command,
                    env=env,
                    stdin=subprocess.DEVNULL,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            except (OSError, subprocess.CalledProcessError):
                print(
                    f"Warning: could not delete subscription {subscription}",
                    file=sys.stderr,
                )
