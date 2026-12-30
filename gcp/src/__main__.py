import os
import sys

from gcp_cli.runner import ROOT, handle_errors


def main() -> None:
    name = sys.argv.pop(1) if len(sys.argv) > 1 else "gcp"
    if name == "google_cloud_platform_delete" or (
        name == "gcp" and sys.argv[1:2] != ["dev"]
    ):
        os.chdir(ROOT)
        os.environ["PWD"] = str(ROOT)
    if name == "gcp":
        from gcp_cli.cli import main as cli

        cli()
    elif name == "google_cloud_platform_delete":
        from gcp_cli.delete import delete

        delete(sys.argv[1:])
    else:
        from gcp_cli.compose import exec_cloud

        exec_cloud(name, *sys.argv[1:])


with handle_errors():
    main()
