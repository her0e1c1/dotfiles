import os
import subprocess

import typer

from gcp_cli.commands import setup, status, target, trigger
from gcp_cli.runner import ROOT, fail


def main() -> None:
    os.environ["DOCKER_CLI_HINTS"] = "false"
    os.chdir(ROOT)
    app = typer.Typer(
        add_completion=os.getenv("_GCP_COMPLETE") == "complete_bash",
        rich_markup_mode=None,
        pretty_exceptions_enable=False,
        context_settings={"help_option_names": ["-h", "--help"]},
    )
    app.command()(target.use)
    app.add_typer(target.app, name="target")
    app.command()(status.status)
    app.add_typer(setup.app, name="setup")
    app.add_typer(trigger.app, name="trigger")
    try:
        app(prog_name="gcp")
    except subprocess.CalledProcessError as error:
        code = error.returncode
        raise SystemExit(code if code > 0 else 128 - code) from None
    except OSError as error:
        fail(str(error), 1)
