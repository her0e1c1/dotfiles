import os
import sys

from gcp_cli.runner import ROOT, fail, handle_errors


def main() -> None:
    name = sys.argv.pop(1) if len(sys.argv) > 1 else "gcp"
    if name != "gcp":
        fail(f"Unknown command: {name}")
    if sys.argv[1:2] != ["dev"]:
        os.chdir(ROOT)
        os.environ["PWD"] = str(ROOT)
    from gcp_cli.cli import main as cli

    cli()


with handle_errors():
    main()
