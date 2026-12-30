import re
from pathlib import Path

from gcp_cli.runner import fail

TARGET_NAME = re.compile(r"[a-z0-9][a-z0-9_-]*")


def target_file(name: str) -> Path:
    if not TARGET_NAME.fullmatch(name):
        fail(
            "A target needs a name like dev (lowercase letters, digits, '-' and '_', starting with a letter or digit).\n"
            "Choose the target to use with gcp use or GCP_TARGET. 'gcp target add' adds one."
        )
    return Path.home() / ".config/gcp" / f"{name}.env"


def region_for_location(location: str) -> str:
    return re.sub(r"(?<=[0-9])-[a-z]\Z", "", location)
