import re
import sys

from gcp_cli.delete.batch import artifacts, cloudrun, pubsub, secretmanager
from gcp_cli.delete.guard import Scope, stop
from gcp_cli.delete.resources import default_network, gcs, project
from gcp_cli.runner import fail, handle_errors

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
TASKS = {
    "project": project,
    "default-network": default_network,
    "artifacts": artifacts,
    "pubsub": pubsub,
    "secretmanager": secretmanager,
    "cloudrun": cloudrun,
}
GCS = {
    "gcs-object": r"gs://[^/]+/.*[^/]",
    "gcs-prefix": r"gs://[^/]+/[^/].*/",
    "gcs-bucket": r"gs://[^/]+/?",
}


def main() -> None:
    args = sys.argv[1:]
    if not args or args[0] in ("-h", "--help"):
        print(USAGE)
        return
    task = args.pop(0)
    if task not in TASKS and task not in GCS:
        fail(USAGE)
    if "-h" in args or "--help" in args:
        print(USAGE)
        return
    execute = args[-1:] == ["--execute"]
    if execute:
        args.pop()
    if task in TASKS:
        if args:
            fail(USAGE)
        TASKS[task](Scope.resolve(execute))
        return
    if len(args) != 1 or not args[0].startswith("gs://"):
        fail(USAGE)
    uri = args[0]
    if any(char in uri for char in "*?#["):
        stop("Specify a literal URI without wildcards or a generation.")
    if not uri.isprintable() or not re.fullmatch(GCS[task], uri):
        stop(f"{task} does not accept {uri}")
    gcs(Scope.resolve(execute), task.removeprefix("gcs-"), uri)


if __name__ == "__main__":
    with handle_errors():
        main()
