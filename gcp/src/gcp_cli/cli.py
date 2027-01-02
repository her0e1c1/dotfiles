import os
import sys

import typer
from typer.completion import completion_init
from typer.core import TyperGroup

from gcp_cli.commands import (
    audit,
    auth,
    billing,
    dev,
    errors,
    gke,
    iam,
    logs,
    pubsub,
    resources,
    setup,
    sql,
    status,
    target,
    trigger,
)
from gcp_cli.runner import ROOT, fail
from gcp_cli.target import TARGET_NAME, read_target, target_file


class CommandGroup(TyperGroup):
    def resolve_command(self, ctx, args):
        result = super().resolve_command(ctx, args)
        if ctx.resilient_parsing and result[1] is None:
            raise SystemExit(0)
        return result


app = typer.Typer(
    cls=CommandGroup,
    help="Manage Google Cloud targets and services. Scripts select a target with GCP_TARGET.",
    epilog="Python 3.13+ required. Set up with 'mise run gcp:sync'.",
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
app.command()(billing.doctor)
app.command()(auth.login)
app.add_typer(auth.app, name="auth")
app.add_typer(setup.app, name="setup")
app.command(short_help="Summarize resources or list one service across locations.")(
    resources.resources
)
app.command()(audit.audit)
app.add_typer(iam.app, name="iam")
app.command("logs")(logs.LogsCommand)
app.command()(errors.errors)
app.command()(billing.billing)
app.add_typer(gke.app, name="gke")
app.add_typer(sql.app, name="sql")
app.add_typer(
    trigger.app, name="trigger", short_help="List, inspect or run Cloud Build triggers."
)
app.add_typer(pubsub.app, name="pubsub")
app.command()(dev.dev)


def delete_enabled() -> bool:
    name = os.getenv("GCP_TARGET", "")
    if not TARGET_NAME.fullmatch(name):
        return False
    path = target_file(name)
    try:
        return path.is_file() and read_target(path).delete_enabled
    except (OSError, UnicodeError):
        return False


def main() -> None:
    if delete_enabled():
        from gcp_cli.commands import delete

        app.add_typer(
            delete.app,
            name="delete",
            cls=CommandGroup,
            short_help="Preview or delete resources in the selected target.",
        )
    args = sys.argv[1:]
    if args[:1] != ["dev"]:
        os.chdir(ROOT)
        os.environ["PWD"] = str(ROOT)
    os.environ["DOCKER_CLI_HINTS"] = "false"
    if not args or (
        len(args) == 1 and args[0] in {"gke", "iam", "sql", "pubsub", "delete"}
    ):
        args.append("--help")
    if "--" in args and not (
        args[0] == "use"
        or (args[0] == "target" and args[1] != "--")
        or args[:2] == ["sql", "upgrade-check"]
    ):
        fail("Unexpected argument: --")
    if os.getenv("_GCP_COMPLETE"):
        completion_init()
    app(args=args, prog_name="gcp")
