import os
from typing import Never

from gcp_cli.compose import exec_cloud
from gcp_cli.runner import fail

USAGE = """Usage: google_cloud_platform_delete <command> [--execute]

Commands:
  gcs-object gs://bucket/path [--execute]   One exact Cloud Storage object
  gcs-prefix gs://bucket/path/ [--execute]  Objects under a Cloud Storage prefix
  gcs-bucket gs://bucket [--execute]        The bucket and all object versions
  project [--execute]                       The entire selected project
  default-network [--execute]               Default VPC, automatic subnets and default firewall rules
  artifacts [--execute]                     All Artifact Registry repositories and their contents
  pubsub [--execute]                        All subscriptions followed by all topics
  secretmanager [--execute]                 All global and regional secrets and versions
  cloudrun [--execute]                      All Cloud Run services and jobs

Select GCP_TARGET with gcp use NAME. Previews and deletions require DELETE_ENABLED=ON in ~/.config/gcp/NAME.env.
The default is a preview. --execute requires confirmation in a terminal.
For project and default-network, type the exact project ID, then confirm deletion with y.
For artifacts, pubsub, secretmanager and cloudrun, confirm the entire preview once with y.
default-network removes firewall rules first. They stay deleted if VPC deletion fails."""

COMMANDS = {
    "gcs-object",
    "gcs-prefix",
    "gcs-bucket",
    "project",
    "default-network",
    "artifacts",
    "pubsub",
    "secretmanager",
    "cloudrun",
}


def delete(args: list[str]) -> Never:
    if (
        not args
        or args[0] in {"", "-h", "--help"}
        or (args[0] in COMMANDS and {"-h", "--help"}.intersection(args))
    ):
        print(USAGE)
        raise SystemExit(0)
    resource, *rest = args
    if resource not in COMMANDS:
        fail(USAGE)
    if resource.startswith("gcs-"):
        if not rest or not rest[0].startswith("gs://"):
            fail(USAGE)
        command = ["src/delete/gcs.py", resource.removeprefix("gcs-"), rest.pop(0)]
    else:
        command = [f"src/delete/{resource}.py"]
    if rest and rest != ["--execute"]:
        fail(USAGE)
    if not os.getenv("GCP_TARGET"):
        fail("No target is selected. Choose one with gcp use.")
    if os.getenv("CLOUDSDK_CORE_PROJECT") or os.getenv("CLOUDSDK_ACTIVE_CONFIG_NAME"):
        fail(
            "Unset CLOUDSDK_CORE_PROJECT and CLOUDSDK_ACTIVE_CONFIG_NAME before deleting."
        )
    if rest and not (os.isatty(0) and os.isatty(1)):
        fail("--execute requires a terminal for both input and output.")
    exec_cloud(*command, *rest)
