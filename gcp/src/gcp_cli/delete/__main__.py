import sys

from .batch import artifacts, pubsub, secretmanager
from .cloudrun import cloudrun
from .guard import Scope
from .project import default_network, project
from .storage import storage

BATCHES = {
    "artifacts": artifacts,
    "pubsub": pubsub,
    "secretmanager": secretmanager,
    "cloudrun": cloudrun,
}


def main(args):
    execute = args[-1:] == ["--execute"]
    if execute:
        args = args[:-1]
    match args:
        case ["gcs-object" | "gcs-prefix" | "gcs-bucket" as command, uri]:
            storage(command.removeprefix("gcs-"), uri, execute)
        case ["project"]:
            project(Scope.load(execute))
        case ["default-network"]:
            default_network(Scope.load(execute))
        case [command] if command in BATCHES:
            scope = Scope.load(execute)
            number = scope.project_number()
            scope.describe()
            BATCHES[command](scope, number)
        case _:
            raise SystemExit("Expected only the resource and optional --execute flag.")


if __name__ == "__main__":
    try:
        main(sys.argv[1:])
    except KeyboardInterrupt:
        sys.exit(130)
