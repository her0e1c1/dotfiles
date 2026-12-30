import os
import subprocess
import sys

import typer
from typer.completion import completion_init

from gcp_cli.commands import (
    audit,
    auth,
    gke,
    services,
    setup,
    sql,
    status,
    target,
    trigger,
)
from gcp_cli.options import Command
from gcp_cli.runner import fail

app = typer.Typer(
    help="Manage Google Cloud targets and services. Scripts select a target with GCP_TARGET.",
    add_completion=False,
    rich_markup_mode=None,
    pretty_exceptions_enable=False,
    context_settings={"help_option_names": ["-h", "--help"]},
)
app.command()(target.use)
app.add_typer(
    target.app,
    name="target",
    short_help="List, add, copy, edit or remove local targets.",
)
app.command(short_help="Check the target, credentials and Kubernetes context.")(
    status.status
)
app.command()(auth.login)
app.add_typer(auth.app, name="auth")
app.add_typer(setup.app, name="setup")
app.command(
    cls=Command, short_help="Summarize resources or list one service across locations."
)(services.resources)
app.command(cls=Command)(audit.audit)
app.command(cls=Command)(services.billing)
app.add_typer(gke.app, name="gke")
app.add_typer(sql.app, name="sql")
app.add_typer(
    trigger.app, name="trigger", short_help="List, inspect or run Cloud Build triggers."
)
app.add_typer(services.pubsub, name="pubsub")
app.command()(services.dev)


def main() -> None:
    args = sys.argv[1:]
    os.environ["DOCKER_CLI_HINTS"] = "false"
    if not args or (len(args) == 1 and args[0] in {"auth", "gke", "sql", "pubsub"}):
        args.append("--help")
    if "--" in args and not (
        args[0] == "use"
        or (args[0] == "target" and args[1] != "--")
        or args[:2] == ["sql", "upgrade-check"]
    ):
        fail("Unexpected argument: --")
    if os.getenv("_GCP_COMPLETE"):
        completion_init()
    try:
        app(args=args, prog_name="gcp")
    except subprocess.CalledProcessError as error:
        code = error.returncode
        raise SystemExit(code if code > 0 else 128 - code) from None
    except OSError as error:
        fail(str(error), 1)
